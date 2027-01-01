(* layout.sml

   Implementation of `signature LAYOUT`.

   Each box is allocated an OUTER rectangle (its margin box). Subtracting the
   box's own margin gives its border rect (the rect reported for its tag, never
   smaller than `min`); subtracting padding gives the content rect its children
   are laid out within. Children are distributed along the main axis with a
   flex-grow pass (leftover space shared by `grow` weight), then positioned with
   `justify` (only when nothing grows) and aligned on the cross axis. The walk
   is recursive, so absolute coordinates compose naturally. *)

structure Layout :> LAYOUT =
struct

  datatype dir = Row | Column
  datatype align = Start | Center | End | Stretch
  datatype justify = JStart | JCenter | JEnd | SpaceBetween | SpaceAround

  type edges = { top : real, right : real, bottom : real, left : real }
  type size  = { w : real, h : real }
  type rect  = { x : real, y : real, w : real, h : real }

  datatype 'a box = Box of
    { dir : dir, justify : justify, align : align
    , grow : real, basis : real option
    , padding : edges, margin : edges, gap : real
    , min : size, tag : 'a option
    , children : 'a box list }

  (* ---- deterministic real formatting (matches Svg.fmtReal) ---- *)
  fun fmtReal r =
    let
      val s = Real.fmt (StringCvt.FIX (SOME 6)) (Real.abs r)
      val (intPart, fracPart) =
        case String.fields (fn c => c = #".") s of
            a :: b :: _ => (a, b)
          | [a] => (a, "")
          | [] => ("0", "")
      val fracTrimmed =
        let
          fun dropZeros [] = [#"0"]
            | dropZeros (c :: cs) = if c = #"0" then dropZeros cs else c :: cs
        in
          String.implode (List.rev (dropZeros (List.rev (String.explode fracPart))))
        end
      val mag = intPart ^ "." ^ fracTrimmed
      val isZero =
        List.all (fn c => c = #"0") (String.explode intPart) andalso fracTrimmed = "0"
      val sign = if r < 0.0 andalso not isZero then "-" else ""
    in
      sign ^ mag
    end

  fun maxr (a, b) = if a > b then a else b

  (* field accessors on a box *)
  fun unbox (Box b) = b

  (* Lay a box out within its outer (margin-box) rect; return pre-order list. *)
  fun layout (outer : rect) (Box b) : ('a option * rect) list =
    let
      val { top, right, bottom, left } = #margin b
      val bx = #x outer + left
      val by = #y outer + top
      val bw = maxr (#w (#min b), #w outer - left - right)
      val bh = maxr (#h (#min b), #h outer - top - bottom)
      val borderRect = { x = bx, y = by, w = bw, h = bh }

      val { top = pt, right = pr, bottom = pb, left = pl } = #padding b
      val content =
        { x = bx + pl, y = by + pt
        , w = maxr (0.0, bw - pl - pr)
        , h = maxr (0.0, bh - pt - pb) }
    in
      (#tag b, borderRect) :: layoutChildren content (Box b)
    end

  and layoutChildren (content : rect) (Box b) =
    let
      val kids = #children b
      val n = List.length kids
    in
      if n = 0 then []
      else
        let
          val isRow = (#dir b = Row)
          val mainSize  = if isRow then #w content else #h content
          val crossSize = if isRow then #h content else #w content

          fun mMargin c =
            let val { top, right, bottom, left } = #margin (unbox c)
            in if isRow then left + right else top + bottom end
          fun mMarginLead c =
            let val { top, left, ... } = #margin (unbox c)
            in if isRow then left else top end
          fun cMargin c =
            let val { top, right, bottom, left } = #margin (unbox c)
            in if isRow then top + bottom else left + right end
          fun baseOf c =
            (case #basis (unbox c) of
                 SOME v => v
               | NONE => if isRow then #w (#min (unbox c)) else #h (#min (unbox c)))
          fun minOf c = if isRow then #w (#min (unbox c)) else #h (#min (unbox c))
          fun growOf c = #grow (unbox c)
          fun naturalCross c =
            if isRow then #h (#min (unbox c)) else #w (#min (unbox c))

          val totalGap = #gap b * real (n - 1)
          val totalGrow = List.foldl (fn (c, acc) => acc + growOf c) 0.0 kids

          (* Resolve main sizes. A child whose size comes out below its `min` is
             frozen at `min` and the free space is shared again among the rest,
             so siblings are placed after its real extent. Each round freezes
             at least one more child, so this terminates. Takes and returns
             (child, frozen size or NONE) / (child, main size) pairs. *)
          fun resolve items =
            let
              fun sizeOr (c, NONE) = baseOf c
                | sizeOr (_, SOME m) = m
              fun growing (c, NONE) = growOf c
                | growing (_, SOME _) = 0.0
              val sumBaseOuter =
                List.foldl (fn (it as (c, _), acc) => acc + sizeOr it + mMargin c)
                           0.0 items
              val free = mainSize - sumBaseOuter - totalGap
              val sumGrow = List.foldl (fn (it, acc) => acc + growing it) 0.0 items
              fun target it =
                sizeOr it
                + (if sumGrow > 0.0 andalso free > 0.0
                   then free * growing it / sumGrow else 0.0)
              fun tooSmall (it as (c, NONE)) = target it < minOf c
                | tooSmall (_, SOME _) = false
            in
              if List.exists tooSmall items then
                resolve (List.map (fn it as (c, _) =>
                           if tooSmall it then (c, SOME (minOf c)) else it) items)
              else List.map (fn it as (c, _) => (c, target it)) items
            end
          val sized = resolve (List.map (fn c => (c, NONE)) kids)

          val consumed =
            List.foldl (fn ((c, ms), acc) => acc + ms + mMargin c) 0.0 sized
            + totalGap
          val leftover = maxr (0.0, mainSize - consumed)

          val (lead, between) =
            if totalGrow > 0.0 then (0.0, #gap b)
            else
              (case #justify b of
                   JStart => (0.0, #gap b)
                 | JCenter => (leftover / 2.0, #gap b)
                 | JEnd => (leftover, #gap b)
                 | SpaceBetween =>
                     (0.0, #gap b + (if n > 1 then leftover / real (n - 1) else 0.0))
                 | SpaceAround =>
                     let val u = leftover / real n
                     in (u / 2.0, #gap b + u) end)

          fun place _ [] = []
            | place cursor ((c, ms) :: cs) =
                let
                  val outerMain = ms + mMargin c
                  val (outerCross, crossOff) =
                    (case #align b of
                         Stretch => (crossSize, 0.0)
                       | Start => (naturalCross c + cMargin c, 0.0)
                       | Center =>
                           let val oc = naturalCross c + cMargin c
                           in (oc, (crossSize - oc) / 2.0) end
                       | End =>
                           let val oc = naturalCross c + cMargin c
                           in (oc, crossSize - oc) end)
                  val outerRect =
                    if isRow then
                      { x = #x content + cursor, y = #y content + crossOff
                      , w = outerMain, h = outerCross }
                    else
                      { x = #x content + crossOff, y = #y content + cursor
                      , w = outerCross, h = outerMain }
                  val sub = layout outerRect c
                in
                  sub @ place (cursor + outerMain + between) cs
                end
        in
          place lead sized
        end
    end

  fun solve { width, height } root =
    layout { x = 0.0, y = 0.0, w = width, h = height } root

  (* ======================================================================
     Everything below was added after `solve`; nothing above is changed and
     nothing below is used by `solve` or `fmtReal`.
     ====================================================================== *)

  (* ---- builders ---- *)
  val noEdges : edges = { top = 0.0, right = 0.0, bottom = 0.0, left = 0.0 }
  fun uniform t : edges = { top = t, right = t, bottom = t, left = t }
  fun symmetric { horizontal, vertical } : edges =
    { top = vertical, right = horizontal, bottom = vertical, left = horizontal }

  val box =
    Box { dir = Row, justify = JStart, align = Stretch
        , grow = 0.0, basis = NONE
        , padding = noEdges, margin = noEdges, gap = 0.0
        , min = { w = 0.0, h = 0.0 }, tag = NONE, children = [] }

  fun mk (dir, justify, align, grow, basis, padding, margin, gap, min, tag,
          children) =
    Box { dir = dir, justify = justify, align = align, grow = grow
        , basis = basis, padding = padding, margin = margin, gap = gap
        , min = min, tag = tag, children = children }

  fun row kids =
    mk (Row, JStart, Stretch, 0.0, NONE, noEdges, noEdges, 0.0,
        { w = 0.0, h = 0.0 }, NONE, kids)
  fun column kids =
    mk (Column, JStart, Stretch, 0.0, NONE, noEdges, noEdges, 0.0,
        { w = 0.0, h = 0.0 }, NONE, kids)
  fun leaf (tag, min) =
    mk (Row, JStart, Stretch, 0.0, NONE, noEdges, noEdges, 0.0, min,
        SOME tag, [])

  fun withTag t (Box { dir, justify, align, grow, basis, padding, margin, gap
                     , min, tag = _, children }) =
    mk (dir, justify, align, grow, basis, padding, margin, gap, min, SOME t,
        children)
  fun withoutTag (Box { dir, justify, align, grow, basis, padding, margin, gap
                      , min, tag = _, children }) =
    mk (dir, justify, align, grow, basis, padding, margin, gap, min, NONE,
        children)
  fun withDir d (Box { dir = _, justify, align, grow, basis, padding, margin
                     , gap, min, tag, children }) =
    mk (d, justify, align, grow, basis, padding, margin, gap, min, tag,
        children)
  fun withJustify j (Box { dir, justify = _, align, grow, basis, padding
                         , margin, gap, min, tag, children }) =
    mk (dir, j, align, grow, basis, padding, margin, gap, min, tag, children)
  fun withAlign a (Box { dir, justify, align = _, grow, basis, padding, margin
                       , gap, min, tag, children }) =
    mk (dir, justify, a, grow, basis, padding, margin, gap, min, tag, children)
  fun withGrow g (Box { dir, justify, align, grow = _, basis, padding, margin
                      , gap, min, tag, children }) =
    mk (dir, justify, align, g, basis, padding, margin, gap, min, tag, children)
  fun withBasis bs (Box { dir, justify, align, grow, basis = _, padding, margin
                        , gap, min, tag, children }) =
    mk (dir, justify, align, grow, bs, padding, margin, gap, min, tag, children)
  fun withPadding p (Box { dir, justify, align, grow, basis, padding = _
                         , margin, gap, min, tag, children }) =
    mk (dir, justify, align, grow, basis, p, margin, gap, min, tag, children)
  fun withMargin m (Box { dir, justify, align, grow, basis, padding
                        , margin = _, gap, min, tag, children }) =
    mk (dir, justify, align, grow, basis, padding, m, gap, min, tag, children)
  fun withGap g (Box { dir, justify, align, grow, basis, padding, margin
                     , gap = _, min, tag, children }) =
    mk (dir, justify, align, grow, basis, padding, margin, g, min, tag,
        children)
  fun withMin m (Box { dir, justify, align, grow, basis, padding, margin, gap
                     , min = _, tag, children }) =
    mk (dir, justify, align, grow, basis, padding, margin, gap, m, tag,
        children)
  fun withChildren kids (Box { dir, justify, align, grow, basis, padding
                             , margin, gap, min, tag, children = _ }) =
    mk (dir, justify, align, grow, basis, padding, margin, gap, min, tag, kids)

  (* ---- intrinsic size ---- *)

  (* Size of a box given its children's measured sizes (same order). *)
  fun measureWith (Box b, kidSizes : size list) : size =
    let
      val isRow = (#dir b = Row)
      val { top = pt, right = pr, bottom = pb, left = pl } = #padding b
      fun step (Box c, s : size, (mainSum, crossMax, n)) =
        let
          val { top, right, bottom, left } = #margin c
          val (own, cross, mM, cM) =
            if isRow then (#w s, #h s, left + right, top + bottom)
            else (#h s, #w s, top + bottom, left + right)
          val base = case #basis c of SOME v => maxr (v, own) | NONE => own
        in
          (mainSum + base + mM, maxr (crossMax, cross + cM), n + 1)
        end
      val (mainSum, crossMax, n) =
        ListPair.foldl step (0.0, 0.0, 0) (#children b, kidSizes)
      val main = if n > 1 then mainSum + #gap b * real (n - 1) else mainSum
      val (cw, ch) = if isRow then (main, crossMax) else (crossMax, main)
    in
      { w = maxr (#w (#min b), cw + pl + pr)
      , h = maxr (#h (#min b), ch + pt + pb) }
    end

  fun measure (bx as Box b) : size =
    measureWith (bx, List.map measure (#children b))

  fun fit bx =
    let
      fun go (bx as Box b) =
        let
          val done = List.map go (#children b)
          val sz = measureWith (bx, List.map #2 done)
          val Box r = bx
        in
          (mk (#dir r, #justify r, #align r, #grow r, #basis r, #padding r,
               #margin r, #gap r, sz, #tag r, List.map #1 done), sz)
        end
    in
      #1 (go bx)
    end

  (* ---- result tree ---- *)
  datatype 'a laid = Laid of
    { tag : 'a option, rect : rect, content : rect, children : 'a laid list }

  (* The arithmetic below repeats `layout` / `layoutChildren` above operation
     for operation, so the rectangles are the same bits; only the shape of the
     result differs (a tree built with an accumulator instead of `@`). *)
  fun layoutT (outer : rect) (Box b) : 'a laid =
    let
      val { top, right, bottom, left } = #margin b
      val bx = #x outer + left
      val by = #y outer + top
      val bw = maxr (#w (#min b), #w outer - left - right)
      val bh = maxr (#h (#min b), #h outer - top - bottom)
      val borderRect = { x = bx, y = by, w = bw, h = bh }

      val { top = pt, right = pr, bottom = pb, left = pl } = #padding b
      val content =
        { x = bx + pl, y = by + pt
        , w = maxr (0.0, bw - pl - pr)
        , h = maxr (0.0, bh - pt - pb) }
    in
      Laid { tag = #tag b, rect = borderRect, content = content
           , children = layoutChildrenT content (Box b) }
    end

  and layoutChildrenT (content : rect) (Box b) =
    let
      val kids = #children b
      val n = List.length kids
    in
      if n = 0 then []
      else
        let
          val isRow = (#dir b = Row)
          val mainSize  = if isRow then #w content else #h content
          val crossSize = if isRow then #h content else #w content

          fun mMargin c =
            let val { top, right, bottom, left } = #margin (unbox c)
            in if isRow then left + right else top + bottom end
          fun cMargin c =
            let val { top, right, bottom, left } = #margin (unbox c)
            in if isRow then top + bottom else left + right end
          fun baseOf c =
            (case #basis (unbox c) of
                 SOME v => v
               | NONE => if isRow then #w (#min (unbox c)) else #h (#min (unbox c)))
          fun minOf c = if isRow then #w (#min (unbox c)) else #h (#min (unbox c))
          fun growOf c = #grow (unbox c)
          fun naturalCross c =
            if isRow then #h (#min (unbox c)) else #w (#min (unbox c))

          val totalGap = #gap b * real (n - 1)
          val totalGrow = List.foldl (fn (c, acc) => acc + growOf c) 0.0 kids

          fun resolve items =
            let
              fun sizeOr (c, NONE) = baseOf c
                | sizeOr (_, SOME m) = m
              fun growing (c, NONE) = growOf c
                | growing (_, SOME _) = 0.0
              val sumBaseOuter =
                List.foldl (fn (it as (c, _), acc) => acc + sizeOr it + mMargin c)
                           0.0 items
              val free = mainSize - sumBaseOuter - totalGap
              val sumGrow = List.foldl (fn (it, acc) => acc + growing it) 0.0 items
              fun target it =
                sizeOr it
                + (if sumGrow > 0.0 andalso free > 0.0
                   then free * growing it / sumGrow else 0.0)
              fun tooSmall (it as (c, NONE)) = target it < minOf c
                | tooSmall (_, SOME _) = false
            in
              if List.exists tooSmall items then
                resolve (List.map (fn it as (c, _) =>
                           if tooSmall it then (c, SOME (minOf c)) else it) items)
              else List.map (fn it as (c, _) => (c, target it)) items
            end
          val sized = resolve (List.map (fn c => (c, NONE)) kids)

          val consumed =
            List.foldl (fn ((c, ms), acc) => acc + ms + mMargin c) 0.0 sized
            + totalGap
          val leftover = maxr (0.0, mainSize - consumed)

          val (lead, between) =
            if totalGrow > 0.0 then (0.0, #gap b)
            else
              (case #justify b of
                   JStart => (0.0, #gap b)
                 | JCenter => (leftover / 2.0, #gap b)
                 | JEnd => (leftover, #gap b)
                 | SpaceBetween =>
                     (0.0, #gap b + (if n > 1 then leftover / real (n - 1) else 0.0))
                 | SpaceAround =>
                     let val u = leftover / real n
                     in (u / 2.0, #gap b + u) end)

          fun place (_, [], acc) = List.rev acc
            | place (cursor, (c, ms) :: cs, acc) =
                let
                  val outerMain = ms + mMargin c
                  val (outerCross, crossOff) =
                    (case #align b of
                         Stretch => (crossSize, 0.0)
                       | Start => (naturalCross c + cMargin c, 0.0)
                       | Center =>
                           let val oc = naturalCross c + cMargin c
                           in (oc, (crossSize - oc) / 2.0) end
                       | End =>
                           let val oc = naturalCross c + cMargin c
                           in (oc, crossSize - oc) end)
                  val outerRect =
                    if isRow then
                      { x = #x content + cursor, y = #y content + crossOff
                      , w = outerMain, h = outerCross }
                    else
                      { x = #x content + crossOff, y = #y content + cursor
                      , w = outerCross, h = outerMain }
                in
                  place (cursor + outerMain + between, cs,
                         layoutT outerRect c :: acc)
                end
        in
          place (lead, sized, [])
        end
    end

  fun solveTree { width, height } root =
    layoutT { x = 0.0, y = 0.0, w = width, h = height } root

  (* Pre-order walk with an explicit stack of sibling lists: no recursion on
     depth and no list appends. *)
  fun walk f init t =
    let
      fun go ([], acc) = acc
        | go ([] :: rest, acc) = go (rest, acc)
        | go ((Laid l :: sibs) :: rest, acc) =
            go (#children l :: sibs :: rest, f (l, acc))
    in
      go ([[t]], init)
    end

  fun flatten t =
    List.rev (walk (fn (l, acc) => (#tag l, #rect l) :: acc) [] t)

  fun count t = walk (fn (_, n) => n + 1) 0 t

  fun inside ({ x, y, w, h } : rect, px : real, py : real) =
    px >= x andalso px < x + w andalso py >= y andalso py < y + h

  fun hitTest t (px, py) =
    let
      fun push (NONE, acc) = acc
        | push (SOME v, acc) = v :: acc
      fun lastHit ([], best) = best
        | lastHit ((k as Laid l) :: ks, best) =
            lastHit (ks, if inside (#rect l, px, py) then SOME k else best)
      fun descend (Laid l, acc) =
        let val acc = push (#tag l, acc)
        in
          case lastHit (#children l, NONE) of
              NONE => acc
            | SOME k => descend (k, acc)
        end
      val Laid r = t
    in
      if inside (#rect r, px, py) then descend (t, []) else []
    end

  fun findTag p t =
    let
      fun go [] = NONE
        | go ([] :: rest) = go rest
        | go ((Laid l :: sibs) :: rest) =
            (case #tag l of
                 SOME v => if p v then SOME (#rect l)
                           else go (#children l :: sibs :: rest)
               | NONE => go (#children l :: sibs :: rest))
    in
      go [[t]]
    end

  fun overflow (t as Laid r) =
    let
      val { x, y, w, h } = #rect r
      fun lo (a : real, b) = if b < a then b else a
      fun step (l : { tag : 'a option, rect : rect, content : rect
                    , children : 'a laid list }, (x0, y0, x1, y1)) =
        let val { x, y, w, h } = #rect l
        in (lo (x0, x), lo (y0, y), maxr (x1, x + w), maxr (y1, y + h)) end
      val (x0, y0, x1, y1) = walk step (x, y, x + w, y + h) t
    in
      { x = x0, y = y0, w = x1 - x0, h = y1 - y0 }
    end

  fun roundHalfUp v = Real.realFloor (v + 0.5)
  fun snapRect ({ x, y, w, h } : rect) : rect =
    let
      val x0 = roundHalfUp x
      val y0 = roundHalfUp y
    in
      { x = x0, y = y0, w = roundHalfUp (x + w) - x0
      , h = roundHalfUp (y + h) - y0 }
    end
  fun snap (Laid l) =
    Laid { tag = #tag l, rect = snapRect (#rect l)
         , content = snapRect (#content l)
         , children = List.map snap (#children l) }

  fun rectToString ({ x, y, w, h } : rect) =
    "(" ^ fmtReal x ^ "," ^ fmtReal y ^ "," ^ fmtReal w ^ "," ^ fmtReal h ^ ")"
end
