(* flex.sml

   Implementation of `signature FLEX`. Section numbers in comments refer to
   CSS Flexible Box Layout Module Level 1 (W3C),
   https://www.w3.org/TR/css-flexbox-1/ . The code is written from that text.

   Three stages:
     1. `annotate` sanitises every node and computes, bottom-up, its
        min-content and max-content widths (9.9), and whether its height
        depends on its width (`wdep`: it holds a `measure` leaf or a wrapping
        row) or its max-content width on its height (`hdep`: a wrapping
        column).
     2. `contentHeight` measures a node at the width it will really have, and
        `maxWidth` at the height; each remembers its last answer.
     3. `layoutNode` walks top-down with definite sizes: collect items, break
        lines (9.3), resolve flexible lengths (9.7), size and place lines and
        items on the cross axis (9.4, 9.6), place on the main axis (9.5). *)

structure Flex :> FLEX =
struct
  datatype dir = Row | Column | RowReverse | ColumnReverse
  datatype wrap = NoWrap | Wrap | WrapReverse
  datatype justify =
    JStart | JCenter | JEnd | SpaceBetween | SpaceAround | SpaceEvenly
  datatype align = datatype Layout.align
  datatype alignContent =
    CStart | CCenter | CEnd | CStretch | CSpaceBetween | CSpaceAround

  type edges = Layout.edges
  type size  = Layout.size
  type rect  = Layout.rect
  type sides = { top : bool, right : bool, bottom : bool, left : bool }

  type cont =
    { dir : dir, wrap : wrap, justify : justify, align : align
    , alignContent : alignContent, padding : edges
    , gapMain : real, gapCross : real }
  type item =
    { grow : real, shrink : real, basis : real option
    , alignSelf : align option, order : int
    , margin : edges, marginAuto : sides }
  type sizing =
    { width : real option, height : real option, min : size
    , max : { w : real option, h : real option } }

  datatype 'a node = N of
    { tag : 'a option, c : cont, i : item, s : sizing
    , measure : (real option -> size) option, kids : 'a node list }

  (* ---- builders ---- *)
  val cont0 : cont =
    { dir = Row, wrap = NoWrap, justify = JStart, align = Stretch
    , alignContent = CStretch, padding = Layout.noEdges
    , gapMain = 0.0, gapCross = 0.0 }
  val item0 : item =
    { grow = 0.0, shrink = 1.0, basis = NONE, alignSelf = NONE, order = 0
    , margin = Layout.noEdges
    , marginAuto = { top = false, right = false, bottom = false, left = false } }
  val sizing0 : sizing =
    { width = NONE, height = NONE, min = { w = 0.0, h = 0.0 }
    , max = { w = NONE, h = NONE } }

  val node =
    N { tag = NONE, c = cont0, i = item0, s = sizing0, measure = NONE
      , kids = [] }

  fun setC f (N { tag, c, i, s, measure, kids }) =
    N { tag = tag, c = f c, i = i, s = s, measure = measure, kids = kids }
  fun setI f (N { tag, c, i, s, measure, kids }) =
    N { tag = tag, c = c, i = f i, s = s, measure = measure, kids = kids }
  fun setS f (N { tag, c, i, s, measure, kids }) =
    N { tag = tag, c = c, i = i, s = f s, measure = measure, kids = kids }

  fun withTag t (N { tag = _, c, i, s, measure, kids }) =
    N { tag = SOME t, c = c, i = i, s = s, measure = measure, kids = kids }
  fun withChildren ks (N { tag, c, i, s, measure, kids = _ }) =
    N { tag = tag, c = c, i = i, s = s, measure = measure, kids = ks }
  fun withMeasure f (N { tag, c, i, s, measure = _, kids }) =
    N { tag = tag, c = c, i = i, s = s, measure = SOME f, kids = kids }

  fun withDir d =
    setC (fn { dir = _, wrap, justify, align, alignContent, padding, gapMain
             , gapCross } =>
            { dir = d, wrap = wrap, justify = justify, align = align
            , alignContent = alignContent, padding = padding
            , gapMain = gapMain, gapCross = gapCross })
  fun withWrap w =
    setC (fn { dir, wrap = _, justify, align, alignContent, padding, gapMain
             , gapCross } =>
            { dir = dir, wrap = w, justify = justify, align = align
            , alignContent = alignContent, padding = padding
            , gapMain = gapMain, gapCross = gapCross })
  fun withJustify j =
    setC (fn { dir, wrap, justify = _, align, alignContent, padding, gapMain
             , gapCross } =>
            { dir = dir, wrap = wrap, justify = j, align = align
            , alignContent = alignContent, padding = padding
            , gapMain = gapMain, gapCross = gapCross })
  fun withAlign a =
    setC (fn { dir, wrap, justify, align = _, alignContent, padding, gapMain
             , gapCross } =>
            { dir = dir, wrap = wrap, justify = justify, align = a
            , alignContent = alignContent, padding = padding
            , gapMain = gapMain, gapCross = gapCross })
  fun withAlignContent ac =
    setC (fn { dir, wrap, justify, align, alignContent = _, padding, gapMain
             , gapCross } =>
            { dir = dir, wrap = wrap, justify = justify, align = align
            , alignContent = ac, padding = padding
            , gapMain = gapMain, gapCross = gapCross })
  fun withPadding p =
    setC (fn { dir, wrap, justify, align, alignContent, padding = _, gapMain
             , gapCross } =>
            { dir = dir, wrap = wrap, justify = justify, align = align
            , alignContent = alignContent, padding = p
            , gapMain = gapMain, gapCross = gapCross })
  fun withGaps { main, cross } =
    setC (fn { dir, wrap, justify, align, alignContent, padding, gapMain = _
             , gapCross = _ } =>
            { dir = dir, wrap = wrap, justify = justify, align = align
            , alignContent = alignContent, padding = padding
            , gapMain = main, gapCross = cross })
  fun withGap g = withGaps { main = g, cross = g }

  fun withGrow g =
    setI (fn { grow = _, shrink, basis, alignSelf, order, margin, marginAuto } =>
            { grow = g, shrink = shrink, basis = basis, alignSelf = alignSelf
            , order = order, margin = margin, marginAuto = marginAuto })
  fun withShrink sh =
    setI (fn { grow, shrink = _, basis, alignSelf, order, margin, marginAuto } =>
            { grow = grow, shrink = sh, basis = basis, alignSelf = alignSelf
            , order = order, margin = margin, marginAuto = marginAuto })
  fun withBasis b =
    setI (fn { grow, shrink, basis = _, alignSelf, order, margin, marginAuto } =>
            { grow = grow, shrink = shrink, basis = b, alignSelf = alignSelf
            , order = order, margin = margin, marginAuto = marginAuto })
  fun withAlignSelf a =
    setI (fn { grow, shrink, basis, alignSelf = _, order, margin, marginAuto } =>
            { grow = grow, shrink = shrink, basis = basis, alignSelf = a
            , order = order, margin = margin, marginAuto = marginAuto })
  fun withOrder k =
    setI (fn { grow, shrink, basis, alignSelf, order = _, margin, marginAuto } =>
            { grow = grow, shrink = shrink, basis = basis
            , alignSelf = alignSelf, order = k, margin = margin
            , marginAuto = marginAuto })
  fun withMargin m =
    setI (fn { grow, shrink, basis, alignSelf, order, margin = _, marginAuto } =>
            { grow = grow, shrink = shrink, basis = basis
            , alignSelf = alignSelf, order = order, margin = m
            , marginAuto = marginAuto })
  fun withMarginAuto a =
    setI (fn { grow, shrink, basis, alignSelf, order, margin, marginAuto = _ } =>
            { grow = grow, shrink = shrink, basis = basis
            , alignSelf = alignSelf, order = order, margin = margin
            , marginAuto = a })

  fun withWidth w =
    setS (fn { width = _, height, min, max } =>
            { width = w, height = height, min = min, max = max })
  fun withHeight h =
    setS (fn { width, height = _, min, max } =>
            { width = width, height = h, min = min, max = max })
  fun withMin m =
    setS (fn { width, height, min = _, max } =>
            { width = width, height = height, min = m, max = max })
  fun withMax m =
    setS (fn { width, height, min, max = _ } =>
            { width = width, height = height, min = min, max = m })

  fun row ks = withChildren ks node
  fun column ks = withDir Column (withChildren ks node)
  fun sized (w, h) = withHeight (SOME h) (withWidth (SOME w) node)
  fun text f = withMeasure f node

  (* Convert a Layout box. `Layout.solve` takes the minimum for the base size
     of a child with no `basis`, where CSS takes the content; a leaf has no
     content, so it is given its minimum along its parent's main axis
     (`minOf`) as a basis. *)
  fun leafBasis (b : 'a Layout.box, minOf : size -> real) =
    case b of
        Layout.Box { basis = NONE, children = [], min, ... } => SOME (minOf min)
      | Layout.Box { basis, ... } => basis
  fun convert basis (Layout.Box b) =
    N { tag = #tag b
      , c = { dir = (case #dir b of Layout.Row => Row | Layout.Column => Column)
            , wrap = NoWrap
            , justify = (case #justify b of
                             Layout.JStart => JStart
                           | Layout.JCenter => JCenter
                           | Layout.JEnd => JEnd
                           | Layout.SpaceBetween => SpaceBetween
                           | Layout.SpaceAround => SpaceAround)
            , align = #align b, alignContent = CStretch
            , padding = #padding b, gapMain = #gap b, gapCross = #gap b }
      , i = { grow = #grow b, shrink = 0.0, basis = basis
            , alignSelf = NONE, order = 0, margin = #margin b
            , marginAuto = #marginAuto item0 }
      , s = { width = NONE, height = NONE, min = #min b
            , max = { w = NONE, h = NONE } }
      , measure = NONE
      , kids =
          let
            val minOf : size -> real =
              case #dir b of Layout.Row => #w | Layout.Column => #h
          in List.map (fn k => convert (leafBasis (k, minOf)) k) (#children b) end }
  fun fromBox (b as Layout.Box { basis, ... }) = convert basis b

  (* ---- sanitised, annotated tree ---- *)

  (* Finite magnitudes are capped here, so that no sum or product below can
     overflow (the largest is free space x shrink x base size, and there are
     far fewer than 1E100 nodes), hence no infinity and no NaN can arise. *)
  val cap = 1E60
  (* non-negative finite, else 0 (NaN fails both comparisons) *)
  fun nn (x : real) =
    if x > 0.0 andalso x < Real.posInf then (if x > cap then cap else x)
    else 0.0
  fun fin (x : real) =
    if not (Real.isFinite x) then 0.0
    else if x > cap then cap
    else if x < ~cap then ~cap
    else x
  fun dim NONE = NONE
    | dim (SOME (x : real)) = if Real.isFinite x then SOME (nn x) else NONE
  fun max0 (x : real) = if x > 0.0 then x else 0.0
  fun rmax (a : real, b) = if b > a then b else a
  fun rmin (a : real, b) = if b < a then b else a

  (* max first, then min, so that min wins when they conflict (CSS 2.1 10.4) *)
  fun clamp (v : real, mn : real, mx : real option) =
    let val v = case mx of SOME m => if v > m then m else v | NONE => v
    in if v < mn then mn else v end

  (* Does `need` fit in `room`? A box sized to its content gives back that
     content's width only up to rounding ((a + b) - b is not always a), and
     text must not wrap for the sake of the last bit, so one part in 1E9 is
     forgiven. *)
  fun fits (need : real, room : real) = need - room <= 1E~9 * need

  (* The sanitised properties of a node, in four groups. Each group has a
     small function of its own to build it: one function that builds all of
     them is large and full of conditional reals, which Poly/ML's code
     generator (5.9.2 on Arm64: "InternalError: asGenReg") has failed to
     compile. The same goes for the layout functions below,
     which are kept short for that reason. *)
  type flow =
    { isRow : bool, rev : bool, wraps : bool, flip : bool
    , justify : justify, align : align, alignContent : alignContent
    , gapMain : real, gapCross : real }
  type flex =
    { grow : real, shrink : real, basis : real option
    , alignSelf : align option, auto : sides }
  type limits =
    { width : real option, height : real option
    , min : size, maxW : real option, maxH : real option }
  type props =
    { flow : flow, flex : flex, lim : limits
    , pad : edges, mar : edges          (* an auto margin side is 0 here *)
    , measure : (real option -> size) option }

  fun cleanFlow (c : cont) : flow =
    { isRow = (case #dir c of Row => true | RowReverse => true | _ => false)
    , rev = (case #dir c of RowReverse => true | ColumnReverse => true
                          | _ => false)
    , wraps = (case #wrap c of NoWrap => false | _ => true)
    , flip = (case #wrap c of WrapReverse => true | _ => false)
    , justify = #justify c, align = #align c, alignContent = #alignContent c
    , gapMain = nn (#gapMain c), gapCross = nn (#gapCross c) }

  fun cleanFlex (i : item) : flex =
    { grow = nn (#grow i), shrink = nn (#shrink i), basis = dim (#basis i)
    , alignSelf = #alignSelf i, auto = #marginAuto i }

  fun cleanSize ({ w, h } : size) : size = { w = nn w, h = nn h }

  fun cleanLimits (s : sizing) : limits =
    { width = dim (#width s), height = dim (#height s), min = cleanSize (#min s)
    , maxW = dim (#w (#max s)), maxH = dim (#h (#max s)) }

  fun cleanPadding ({ top, right, bottom, left } : edges) : edges =
    { top = nn top, right = nn right, bottom = nn bottom, left = nn left }

  (* an auto side counts as 0 here; its share of free space is added in
     layout *)
  fun cleanSide (auto, v) = if auto then 0.0 else fin v
  fun cleanMargin ({ top, right, bottom, left } : edges, au : sides) : edges =
    { top = cleanSide (#top au, top), right = cleanSide (#right au, right)
    , bottom = cleanSide (#bottom au, bottom), left = cleanSide (#left au, left) }

  fun props (c : cont, i : item, s : sizing, measure) : props =
    { flow = cleanFlow c, flex = cleanFlex i, lim = cleanLimits s
    , pad = cleanPadding (#padding c)
    , mar = cleanMargin (#margin i, #marginAuto i), measure = measure }

  fun isRow (p : props) = #isRow (#flow p)
  fun rev (p : props) = #rev (#flow p)
  fun wraps (p : props) = #wraps (#flow p)
  fun flip (p : props) = #flip (#flow p)
  fun gapMain (p : props) = #gapMain (#flow p)
  fun gapCross (p : props) = #gapCross (#flow p)
  fun width (p : props) = #width (#lim p)
  fun height (p : props) = #height (#lim p)
  fun hPad (p : props) = #left (#pad p) + #right (#pad p)
  fun vPad (p : props) = #top (#pad p) + #bottom (#pad p)
  fun hMargin (p : props) = #left (#mar p) + #right (#mar p)
  fun vMargin (p : props) = #top (#mar p) + #bottom (#mar p)

  (* A border box is never smaller than its padding (9.7 step 4d floors the
     content box at zero), so the minimum in force is the larger of the two. *)
  fun minW (p : props) = rmax (#w (#min (#lim p)), hPad p)
  fun minH (p : props) = rmax (#h (#min (#lim p)), vPad p)
  fun clampW (p : props, v) = clamp (v, minW p, #maxW (#lim p))
  fun clampH (p : props, v) = clamp (v, minH p, #maxH (#lim p))

  (* Content-box size of a border box. Measurement and layout must both use
     this one expression: a width that differed in the last bit would miss
     the measurement memo at every level of a deep tree. *)
  fun innerWidth (p : props, bw : real) =
    max0 (bw - #left (#pad p) - #right (#pad p))
  fun innerHeight (p : props, bh : real) =
    max0 (bh - #top (#pad p) - #bottom (#pad p))

  datatype 'a an = A of
    { p : props, tag : 'a option
    , kids : (int * 'a an) list      (* in layout (`order`) order, with the
                                        source index of each *)
      (* min-content and max-content border-box widths: of the content alone,
         whatever the node's own width, minimum and maximum say *)
    , minC : real, maxC : real
    , natH : real                    (* leaf: border-box height at maxC *)
    , wdep : bool                    (* does the height depend on the width? *)
      (* the last width the content height was asked for, and the answer:
         layout asks again for the width that its parent's measurement used,
         so this one entry keeps nested wrapping content linear *)
    , memo : (real * real) option ref
      (* does the max-content width depend on the height? A wrapping column
         needs more columns when it is held lower. And the last answer. *)
    , hdep : bool, wmemo : (real * real) option ref }

  (* Is the child's cross size that of its line (9.4 step 11)? *)
  fun stretches (par : props, p : props) =
    let
      val al = case #alignSelf (#flex p) of
                   SOME a => a | NONE => #align (#flow par)
      val au = #auto (#flex p)
    in
      (case al of Stretch => true | _ => false)
      andalso
      (if isRow par
       then not (Option.isSome (height p)) andalso not (#top au orelse #bottom au)
       else not (Option.isSome (width p)) andalso not (#left au orelse #right au))
    end

  (* Used width of a box that is not stretched, with `room` for its border
     box and max-content width `hi`: its own width, else fit-content (CSS
     Sizing 3, section 2.1). *)
  fun fitTo (A { p, minC, ... } : 'a an, hi : real, room : real) =
    clampW (p, case width p of
                   SOME w => w
                 | NONE => rmin (hi, rmax (minC, room)))
  fun fitWidth (kid as A { maxC, ... } : 'a an, room) = fitTo (kid, maxC, room)

  (* Width of a child of a column container whose content box is `innerW`
     wide. A stretched child of a single-line container has the container's
     width from the start (9.8 rule 1), so its height is measured there. *)
  fun columnChildWidth (par : props, innerW : real) (kid as A { p, ... } : 'a an) =
    let val room = max0 (innerW - hMargin p)
    in
      if stretches (par, p) andalso not (wraps par) then clampW (p, room)
      else fitWidth (kid, room)
    end

  (* Stable merge sort of (key, value) pairs by key; merges are tail
     recursive. Recursion depth is log n. *)
  fun sortByKey (xs : (int * 'b) list) : (int * 'b) list =
    let
      fun merge ([], ys, acc) = List.revAppend (acc, ys)
        | merge (xs, [], acc) = List.revAppend (acc, xs)
        | merge (xs as (x as (kx, _)) :: xt, ys as (y as (ky, _)) :: yt, acc) =
            if ky < kx then merge (xs, yt, y :: acc)
            else merge (xt, ys, x :: acc)
      fun split (0, rest, acc) = (List.rev acc, rest)
        | split (_, [], acc) = (List.rev acc, [])
        | split (k, x :: rest, acc) = split (k - 1, rest, x :: acc)
      fun sort (xs, n) =
        if n < 2 then xs
        else
          let
            val h = n div 2
            val (a, b) = split (h, xs, [])
          in
            merge (sort (a, h), sort (b, n - h), [])
          end
    in
      sort (xs, List.length xs)
    end

  (* One flex item: a child with its sizes and margins mapped onto the main
     and cross axes of its container. `lead` is the side met first in the
     direction of flow, so reversed directions swap the physical sides. *)
  type axis = { lead : real, trail : real, aLead : bool, aTrail : bool }
  type 'a fitem =
    { k : 'a an, idx : int
    , base : real, hypo : real       (* flex base size, and that clamped *)
    , inner : real                   (* base less padding: the shrink weight *)
    , minM : real, maxM : real option
    , grow : real, shrink : real
    , m : axis, c : axis             (* margins: main axis, cross axis *)
    , cross : real option }          (* hypothetical cross size, if known *)

  fun hAxis (p : props, swap : bool) : axis =
    let val m = #mar p and a = #auto (#flex p)
    in
      if swap then { lead = #right m, trail = #left m
                   , aLead = #right a, aTrail = #left a }
      else { lead = #left m, trail = #right m
           , aLead = #left a, aTrail = #right a }
    end
  fun vAxis (p : props, swap : bool) : axis =
    let val m = #mar p and a = #auto (#flex p)
    in
      if swap then { lead = #bottom m, trail = #top m
                   , aLead = #bottom a, aTrail = #top a }
      else { lead = #top m, trail = #bottom m
           , aLead = #top a, aTrail = #bottom a }
    end
  fun both (a : axis) = #lead a + #trail a

  fun outerHypo (it : 'a fitem) = #hypo it + both (#m it)

  fun gaps (gap : real, n) = if n > 1 then gap * real (n - 1) else 0.0

  (* 9.3 step 5: collect items into lines. A line takes items while their
     outer hypothetical sizes (plus gaps) fit; it always takes at least one. *)
  fun breakLines (wrapping : bool, mainSize : real, gap : real)
                 (items : 'a fitem list) : 'a fitem list list =
    if not wrapping then [items]
    else
      let
        fun go ([], [], lines) = List.rev lines
          | go ([], cur, lines) = List.rev (List.rev cur :: lines)
          | go (it :: rest, [], lines) = goW (rest, [it], outerHypo it, lines)
          | go (its, cur, lines) = go (its, [], List.rev cur :: lines)
        and goW ([], cur, _, lines) = go ([], cur, lines)
          | goW (it :: rest, cur, used, lines) =
              let val used' = used + gap + outerHypo it
              in
                if fits (used', mainSize)
                then goW (rest, it :: cur, used', lines)
                else go (it :: rest, [], List.rev cur :: lines)
              end
      in
        go (items, [], [])
      end

  (* ---- 9.7 Resolving flexible lengths, for one line ---- *)

  type 'a flexing =
    { items : 'a fitem vector, growing : bool
    , room : real                    (* container size less the gaps *)
    , raw : real array               (* size before clamping, this round *)
    , target : real array            (* and after *)
    , frozen : bool array }

  (* 4e: freeze the items whose (clamped, raw) sizes satisfy `pred`; was
     there one? *)
  fun freezeIf pred ({ items, raw, target, frozen, ... } : 'a flexing) =
    let
      val n = Vector.length items
      fun go (i, any) =
        if i >= n then any
        else if Array.sub (frozen, i) then go (i + 1, any)
        else if pred (Array.sub (target, i), Array.sub (raw, i))
        then (Array.update (frozen, i, true); go (i + 1, true))
        else go (i + 1, any)
    in
      go (0, false)
    end

  (* step 2: freeze inflexible items at their hypothetical size *)
  fun freezeInflexible ({ items, growing, target, frozen, ... } : 'a flexing) =
    Vector.appi
      (fn (i, it) =>
         if (if growing then not (#grow it > 0.0) orelse #base it > #hypo it
             else not (#shrink it > 0.0) orelse #base it < #hypo it)
         then (Array.update (target, i, #hypo it);
               Array.update (frozen, i, true))
         else ())
      items

  (* free space: frozen items at their target, the rest at their base *)
  fun freeSpace ({ items, room, target, frozen, ... } : 'a flexing) =
    room
    - Vector.foldli
        (fn (i, it, acc) =>
           acc + (if Array.sub (frozen, i) then Array.sub (target, i)
                  else #base it) + both (#m it))
        0.0 items

  fun unfrozenSum (f : 'a fitem -> real)
                  ({ items, frozen, ... } : 'a flexing) =
    Vector.foldli
      (fn (i, it, acc) => if Array.sub (frozen, i) then acc else acc + f it)
      0.0 items

  fun anyUnfrozen ({ frozen, ... } : 'a flexing) =
    Array.exists not frozen

  (* 4c: the size each item wants when `rem` is shared in proportion to
     `weight`, which sums to `total` *)
  fun wanted (rem : real, total : real, weight : 'a fitem -> real) it =
    if total > 0.0 then #base it + rem * weight it / total else #base it

  (* 4c and 4d: set the unfrozen items' sizes; the total min/max violation *)
  fun shareOut want ({ items, raw, target, frozen, ... } : 'a flexing) : real =
    Vector.foldli
      (fn (i, it, acc) =>
         if Array.sub (frozen, i) then acc
         else
           let
             val t = want it
             val c = clamp (t, #minM it, #maxM it)
           in
             Array.update (raw, i, t);
             Array.update (target, i, c);
             acc + (c - t)
           end)
      0.0 items

  fun shrinkWeight (it : 'a fitem) = #shrink it * #inner it

  (* 4b: a factor sum below 1 hands out only that fraction. What is left is
     also held to the sign of the direction, against rounding. *)
  fun toShare (growing, initialFree : real, remaining : real, sumF : real) =
    let
      val scaled = initialFree * sumF
      val r = if sumF < 1.0 andalso Real.abs scaled < Real.abs remaining
              then scaled else remaining
    in
      if growing then max0 r else if r < 0.0 then r else 0.0
    end

  fun flexLoop (st : 'a flexing, initialFree : real) =
    if not (anyUnfrozen st) then ()
    else
      let
        val growing = #growing st
        val sumF = unfrozenSum (if growing then #grow else #shrink) st
        val rem = toShare (growing, initialFree, freeSpace st, sumF)
        val violation =
          if growing then shareOut (wanted (rem, sumF, #grow)) st
          else shareOut (wanted (rem, unfrozenSum shrinkWeight st, shrinkWeight)) st
        val progressed =
          if violation > 0.0 then freezeIf (fn (c, t) => c > t) st
          else if violation < 0.0 then freezeIf (fn (c, t) => c < t) st
          else freezeIf (fn _ => true) st
      in
        (* `progressed` is always true (a non-zero total has a term of its
           sign); freezing all otherwise is only a guard against looping *)
        if progressed then flexLoop (st, initialFree)
        else ignore (freezeIf (fn _ => true) st)
      end

  (* The used main size of each item, in order. *)
  fun resolveFlex (mainSize : real, gap : real) (line : 'a fitem list)
      : real list =
    let
      val items = Vector.fromList line
      val n = Vector.length items
      val room = mainSize - gaps (gap, n)
      val sumHypo = Vector.foldl (fn (it, acc) => acc + outerHypo it) 0.0 items
      val st =
        { items = items, growing = sumHypo < room, room = room
        , raw = Array.array (n, 0.0), target = Array.array (n, 0.0)
        , frozen = Array.array (n, false) }
      val () = freezeInflexible st
      val () = flexLoop (st, freeSpace st)
    in
      Array.foldr (op ::) [] (#target st)
    end

  (* ---- measuring ---- *)

  (* Width contribution of a child to its container (9.9.3): its width if it
     has one, else its content's, within min and max, plus margins. *)
  fun contribution (p : props, content : real) =
    clampW (p, case width p of SOME w => w | NONE => content) + hMargin p

  (* The same along the main axis of a row: a `basis` is an upper bound if
     the child cannot grow and a lower bound if it cannot shrink (9.9.1.3). *)
  fun rowContribution (p : props, content : real) =
    case #basis (#flex p) of
        NONE => contribution (p, content)
      | SOME b =>
          let
            val b = rmax (b, hPad p)
            val w = case width p of SOME w => w | NONE => content
            val w = if #grow (#flex p) > 0.0 then w else rmin (w, b)
            val w = if #shrink (#flex p) > 0.0 then w else rmax (w, b)
          in
            clampW (p, w) + hMargin p
          end

  fun sumWidths (gap, ws : real list) =
    List.foldl (op +) 0.0 ws + gaps (gap, List.length ws)
  fun widest (ws : real list) = List.foldl (fn (w, m) => rmax (m, w)) 0.0 ws

  (* Border-box height of a child that a single-line row of known content
     height stretches: definite before anything else (9.8 rule 1). *)
  fun stretchedHeight (par : props, innerH : real option) (p : props) =
    case innerH of
        SOME h => if not (wraps par) andalso stretches (par, p)
                  then SOME (clampH (p, max0 (h - vMargin p))) else NONE
      | NONE => NONE

  fun firstOf (a : real option, b) = case a of SOME _ => a | NONE => b

  (* one-entry memo tables *)
  fun remembered (ref NONE, _) = NONE
    | remembered (ref (SOME (k0 : real, v : real)), k) =
        if Real.== (k0, k) then SOME v else NONE
  fun remember (r, k : real, v : real) = (r := SOME (k, v); v)

  (* Border-box height of a node's content when its border box is `w` wide,
     before the node's own height, minimum and maximum. *)
  fun contentHeight (A a : 'a an, w : real) : real =
    if List.null (#kids a) andalso (not (#wdep a) orelse fits (#maxC a, w))
    then #natH a
    else
      let val key = if #wdep a then w else 0.0
      in
        case remembered (#memo a, key) of
            SOME h => h
          | NONE => remember (#memo a, key, heightAt (A a, w))
      end

  and heightAt (A a, w) =
    let
      val p = #p a
      val inner = innerWidth (p, w)
      val h =
        case (#kids a, #measure p) of
            ([], SOME f) => nn (#h (f (SOME inner)))
          | (kids, _) =>
              if isRow p then rowHeight (p, kids, inner)
              else columnHeight (p, kids, inner)
    in
      max0 h + vPad p
    end

  (* The lines are broken (9.3) and the widths flexed (9.7) exactly as layout
     will do, so every child is measured at the width it will get. *)
  and rowHeight (p, kids, innerW) =
    let
      val gap = gapMain p
      fun lineHeight line =
        ListPair.foldl
          (fn (it, main, h) => rmax (h, rowItemCross (it, main) + both (#c it)))
          0.0 (line, resolveFlex (innerW, gap) line)
      val lines =
        breakLines (wraps p, innerW, gap) (List.map (mkRowItem (p, NONE)) kids)
    in
      List.foldl (fn (line, h) => h + lineHeight line) 0.0 lines
      + gaps (gapCross p, List.length lines)
    end

  (* The children's hypothetical heights; the tallest line of a wrapping
     column. *)
  and columnHeight (p, kids, innerW) =
    let
      val gap = gapMain p
      fun length line =
        List.foldl (fn (it, h) => h + outerHypo it) 0.0 line
        + gaps (gap, List.length line)
    in
      widest (List.map length (columnLines (p, kids, innerW, NONE)))
    end

  (* Lines of a column whose border box is `h` high, if that is known;
     failing that, its own `height` or `max` is the limit. *)
  and columnLines (p, kids, innerW, h) =
    let
      val items = List.map (mkColItem (p, innerW)) kids
    in
      case firstOf (h, firstOf (height p, #maxH (#lim p))) of
          SOME h =>
            breakLines (wraps p, innerHeight (p, clampH (p, h)), gapMain p) items
        | NONE => [items]
    end

  (* 9.4 step 7: hypothetical cross size (height) of a row item whose main
     size is known. *)
  and rowItemCross (it : 'a fitem, main : real) : real =
    case #cross it of
        SOME c => c
      | NONE =>
          let val A { p, ... } = #k it
          in clampH (p, contentHeight (#k it, main)) end

  (* Flex base size (9.2 step 3) of a child of a row whose content box is
     `innerH` high, if that is known: `basis`, else `width`, else max-content.
     It is not clamped by min or max; only floored at the padding, as any
     border-box length is (CSS Sizing 3, `box-sizing`). *)
  and rowBase (par, innerH, kid as A { p, ... }) =
    case firstOf (#basis (#flex p), width p) of
        SOME v => rmax (v, hPad p)
      | NONE => maxWidth (kid, stretchedHeight (par, innerH) p)

  and mkRowItem (par, innerH) (idx, kid as A { p, ... }) : 'a fitem =
    let val base = rowBase (par, innerH, kid)
    in
      { k = kid, idx = idx, base = base, hypo = clampW (p, base)
      , inner = base - hPad p, minM = minW p, maxM = #maxW (#lim p)
      , grow = #grow (#flex p), shrink = #shrink (#flex p)
      , m = hAxis (p, rev par), c = vAxis (p, flip par)
      , cross = Option.map (fn h => clampH (p, h)) (height p) }
    end

  (* The same for a child of a column `w` wide: `basis`, else `height`, else
     the height of its content at that width. *)
  and columnBase (kid as A { p, ... }, w) =
    case firstOf (#basis (#flex p), height p) of
        SOME v => rmax (v, vPad p)
      | NONE => contentHeight (kid, w)

  and mkColItem (par, innerW) (idx, kid as A { p, ... }) : 'a fitem =
    let
      val w = columnChildWidth (par, innerW) kid
      val base = columnBase (kid, w)
    in
      { k = kid, idx = idx, base = base, hypo = clampH (p, base)
      , inner = base - vPad p, minM = minH p, maxM = #maxH (#lim p)
      , grow = #grow (#flex p), shrink = #shrink (#flex p)
      , m = vAxis (p, rev par), c = hAxis (p, flip par)
      , cross = SOME w }
    end

  (* Max-content border-box width of a node whose border box is `h` high, if
     that is known. *)
  and maxWidth (A a : 'a an, h : real option) : real =
    case h of
        NONE => #maxC a
      | SOME h =>
          if not (#hdep a) then #maxC a
          else
            (case remembered (#wmemo a, h) of
                 SOME w => w
               | NONE => remember (#wmemo a, h, widestContent (#p a, #kids a, SOME h)))

  (* Max-content width from the children (9.9.1, 9.9.2), padding included. *)
  and widestContent (p, kids, h) =
    let
      val innerH = Option.map (fn h => innerHeight (p, h)) h
      fun inRow (_, kid as A k) =
        rowContribution (#p k, maxWidth (kid, stretchedHeight (p, innerH) (#p k)))
      fun inColumn (_, A k) = contribution (#p k, #maxC k)
      val w =
        if isRow p then sumWidths (gapMain p, List.map inRow kids)
        else
          let val w = widest (List.map inColumn kids)
          in if wraps p then columnWrapWidth (p, kids, w, h) else w end
    in
      max0 w + hPad p
    end

  (* 9.9.2, multi-line column: lay the children out in as much width as the
     widest of them wants, and add up the widths of the lines. *)
  and columnWrapWidth (p, kids, avail, h) =
    let
      fun lineWidth line =
        widest (List.map (fn it => getOpt (#cross it, 0.0) + both (#c it)) line)
    in
      sumWidths (gapCross p, List.map lineWidth (columnLines (p, kids, avail, h)))
    end

  (* Min-content width likewise; it never depends on the height. *)
  fun narrowestContent (p : props, kids : (int * 'a an) list) =
    let
      fun least f (_, A k) = f (#p k, #minC k)
      val w =
        if not (isRow p) then widest (List.map (least contribution) kids)
        else
          let val ws = List.map (least rowContribution) kids
          in if wraps p then widest ws else sumWidths (gapMain p, ws) end
    in
      max0 w + hPad p
    end

  fun leafSize (p : props) : size =
    case #measure p of
        SOME f => cleanSize (f NONE)
      | NONE => { w = 0.0, h = 0.0 }

  (* The children numbered in source order, then sorted by `order`. *)
  fun inOrder (kids : (int * 'a an) list, orders : int list) =
    if List.all (fn k => k = 0) orders then kids
    else List.map #2 (sortByKey (ListPair.zip (orders, kids)))

  fun annotate (N { tag, c, i, s, measure, kids }) : 'a an =
    let
      val p = props (c, i, s, measure)
    in
      case kids of
          [] => annotateLeaf (tag, p)
        | _ =>
            annotateBox (tag, p, inOrder (number (0, kids, []),
                                          List.map (fn N k => #order (#i k)) kids))
    end

  and number (_, [], acc) = List.rev acc
    | number (k, nd :: rest, acc) = number (k + 1, rest, (k, annotate nd) :: acc)

  and annotateLeaf (tag, p) =
    let
      val { w, h } = leafSize p
      val w = w + hPad p
    in
      (* how far the content of a leaf can be narrowed is not known: a
         `measure` function is taken to have no minimum *)
      A { p = p, tag = tag, kids = []
        , minC = hPad p, maxC = w
        , natH = h + vPad p, wdep = Option.isSome (#measure p), memo = ref NONE
        , hdep = false, wmemo = ref NONE }
    end

  and annotateBox (tag, p, kids) =
    let
      val lo = narrowestContent (p, kids)
      val hi = widestContent (p, kids, Option.map (fn h => clampH (p, h)) (height p))
    in
      A { p = p, tag = tag, kids = kids
        , minC = lo, maxC = rmax (lo, hi), natH = 0.0
        , wdep = (isRow p andalso wraps p)
                 orelse List.exists (fn (_, A k) => #wdep k) kids
        , memo = ref NONE
        , hdep = if isRow p then not (wraps p) andalso
                                 List.exists (fn (_, A k) => #hdep k) kids
                 else wraps p
        , wmemo = ref NONE }
    end

  (* ---- layout ---- *)

  (* Offset before the first of n things, and space between them, when `free`
     is shared out; `gap` is always there. Without room, space-between falls
     back to the start of the flow, and space-around and space-evenly to
     "safe center" (CSS Box Alignment 3, 4.5 and 5.3): the physical start
     edge, which in a reversed flow is its far end. *)
  fun safeStart (reversed, free : real) = if reversed then free else 0.0
  fun spaceBetween (gap, free : real, n) =
    (0.0, if free > 0.0 andalso n > 1 then gap + free / real (n - 1) else gap)
  fun spaceAround (gap, free : real, n, reversed) =
    if free > 0.0 then
      let val u = free / real n in (u / 2.0, gap + u) end
    else (safeStart (reversed, free), gap)
  fun spaceEvenly (gap, free : real, n, reversed) =
    if free > 0.0 then
      let val u = free / real (n + 1) in (u, gap + u) end
    else (safeStart (reversed, free), gap)

  fun justified (p : props, free : real, n) =
    let val gap = gapMain p
    in
      case #justify (#flow p) of
          JStart => (0.0, gap)
        | JCenter => (free / 2.0, gap)
        | JEnd => (free, gap)
        | SpaceBetween => spaceBetween (gap, free, n)
        | SpaceAround => spaceAround (gap, free, n, rev p)
        | SpaceEvenly => spaceEvenly (gap, free, n, rev p)
    end

  fun autoCount (a : axis) =
    (if #aLead a then 1 else 0) + (if #aTrail a then 1 else 0)

  (* 9.5: main-axis offset of each item of a line from the line's main start:
     auto margins first (step 12.1), then `justify`. *)
  fun mainOffsets (p : props, mainSize : real)
                  (line : ('a fitem * real) list) : real list =
    let
      val n = List.length line
      val autos = List.foldl (fn ((it, _), a) => a + autoCount (#m it)) 0 line
      val used = List.foldl (fn ((it, w), u) => u + w + both (#m it)) 0.0 line
      val free = mainSize - (used + gaps (gapMain p, n))
      val share = if free > 0.0 andalso autos > 0 then free / real autos else 0.0
      val (lead, between) =
        if share > 0.0 then (0.0, gapMain p) else justified (p, free, n)
    in
      placeItems (share, between) (lead, line, [])
    end

  and placeItems _ (_, [], acc) = List.rev acc
    | placeItems (share, between) (cursor, (it, size) :: rest, acc) =
        let
          val m = #m it
          val pos = cursor + #lead m + (if #aLead m then share else 0.0)
          val next = pos + size + #trail m + (if #aTrail m then share else 0.0)
        in
          placeItems (share, between) (next + between, rest, pos :: acc)
        end

  (* `alignContent`: offset of the first line, space between lines, and what
     is added to each line's cross size *)
  fun linesAligned (p : props, free : real, l) =
    let
      val gap = gapCross p
      fun plain (lead, between) = (lead, between, 0.0)
    in
      case #alignContent (#flow p) of
          CStart => plain (0.0, gap)
        | CEnd => plain (free, gap)
        | CCenter => plain (free / 2.0, gap)
        | CStretch => (0.0, gap, if free > 0.0 then free / real l else 0.0)
        | CSpaceBetween => plain (spaceBetween (gap, free, l))
        | CSpaceAround => plain (spaceAround (gap, free, l, flip p))
    end

  (* 9.4 step 8 and 9.6 step 15-16: offset of each line from the cross start,
     and its cross size. *)
  fun lineBoxes (p : props, crossSize : real) (natural : real list)
      : (real * real) list =
    if not (wraps p) then List.map (fn _ => (0.0, crossSize)) natural
    else
      let
        val l = List.length natural
        val free = crossSize - sumWidths (gapCross p, natural)
        val (lead, between, grow) = linesAligned (p, free, l)
        fun go (_, [], acc) = List.rev acc
          | go (cursor, c :: rest, acc) =
              let val c = c + grow
              in go (cursor + c + between, rest, (cursor, c) :: acc) end
      in
        go (lead, natural, [])
      end

  (* 9.6 steps 13-14: offset of an item within its line, `free` being the
     line's cross size less the item's outer one *)
  fun crossOffset (par : props, it : 'a fitem, free : real) =
    let
      val A { p, ... } = #k it
      val c = #c it
    in
      if #aLead c orelse #aTrail c then
        (if not (free > 0.0) then 0.0
         else if #aLead c andalso #aTrail c then free / 2.0
         else if #aLead c then free
         else 0.0)
      else
        (case getOpt (#alignSelf (#flex p), #align (#flow par)) of
             Start => 0.0
           | Stretch => 0.0
           | Center => free / 2.0
           | End => free)
    end

  (* 9.4 step 11: used cross size of an item, and its offset from the cross
     start of its line. *)
  fun crossPlace (par : props, lineCross : real) (it : 'a fitem, hypo : real)
      : real * real =
    let
      val A { p, ... } = #k it
      val margins = both (#c it)
      val cross =
        if not (stretches (par, p)) then hypo
        else if isRow par then clampH (p, max0 (lineCross - margins))
        else clampW (p, max0 (lineCross - margins))
    in
      (#lead (#c it) + crossOffset (par, it, lineCross - cross - margins), cross)
    end

  (* Is the height of a child, as laid out, definite (9.8)? In a column, if
     the container's is (`known`) or the flex basis is; in a row, if it is its
     own or its line's. *)
  fun heightKnown (par : props, known : bool) (p : props) =
    Option.isSome (height p)
    orelse (if isRow par then stretches (par, p)
            else known orelse Option.isSome (#basis (#flex p)))

  (* 9.4 step 7: hypothetical cross size of an item whose main size is known.
     A column item's width was found with its base size, and stays unless it
     depends on the height the item has now been given. *)
  fun itemCross (p : props, known : bool, innerW : real)
                (it : 'a fitem, main : real) =
    let val kid as A { p = kp, hdep, ... } = #k it
    in
      if isRow p then rowItemCross (it, main)
      else if hdep andalso heightKnown (p, known) kp
              andalso (wraps p orelse not (stretches (p, kp)))
      then fitTo (kid, maxWidth (kid, SOME main), max0 (innerW - hMargin kp))
      else getOpt (#cross it, 0.0)
    end

  (* One line, sized: items with their used main sizes, their hypothetical
     cross sizes, and the cross size the line needs (9.4 step 8). *)
  fun sizeLine (p : props, known : bool, mainSize : real, crossSize : real)
               (line : 'a fitem list) =
    let
      val withMain = ListPair.zip (line, resolveFlex (mainSize, gapMain p) line)
      val crosses = List.map (itemCross (p, known, crossSize)) withMain
    in
      (withMain, crosses,
       widest (ListPair.map (fn (it, c) => c + both (#c it)) (line, crosses)))
    end

  (* Physical border box of an item, given its offset and size on each axis
     in the direction of flow. *)
  fun itemRect (p : props, content : rect, mainSize : real, crossSize : real)
               (mOff : real, main : real, cOff : real, cross : real) : rect =
    let
      val m = if rev p then mainSize - mOff - main else mOff
      val c = if flip p then crossSize - cOff - cross else cOff
    in
      if isRow p then { x = #x content + m, y = #y content + c, w = main, h = cross }
      else { x = #x content + c, y = #y content + m, w = cross, h = main }
    end

  (* `known`: is the height of `r` definite? *)
  fun layoutNode (A { p, tag, kids, ... } : 'a an, r : rect, known : bool)
      : 'a Layout.laid =
    let
      val content : rect =
        { x = #x r + #left (#pad p), y = #y r + #top (#pad p)
        , w = innerWidth (p, #w r), h = innerHeight (p, #h r) }
    in
      Layout.Laid { tag = tag, rect = r, content = content
                  , children = if List.null kids then []
                               else layoutKids (p, content, known, kids) }
    end

  and layoutKids (p, content, known, kids) =
    let
      val (mainSize, crossSize) =
        if isRow p then (#w content, #h content) else (#h content, #w content)
      val items =
        if isRow p then List.map (mkRowItem (p, if known then SOME crossSize else NONE)) kids
        else List.map (mkColItem (p, crossSize)) kids
      val lines = List.map (sizeLine (p, known, mainSize, crossSize))
                           (breakLines (wraps p, mainSize, gapMain p) items)
      val boxes = lineBoxes (p, crossSize) (List.map #3 lines)
      val out = Array.array (List.length kids, NONE)
      val rectOf = itemRect (p, content, mainSize, crossSize)
    in
      ListPair.app (placeLine (p, known, mainSize, rectOf, out)) (lines, boxes);
      Array.foldr (fn (SOME l, acc) => l :: acc | (NONE, acc) => acc) [] out
    end

  and placeLine (p, known, mainSize, rectOf, out)
                ((withMain, crosses, _), (lineStart, lineCross)) =
    let
      fun kidKnown (A k) = heightKnown (p, known) (#p k)
      fun go ((it, main) :: ms, hypo :: cs, mOff :: os) =
            let val (cOff, cross) = crossPlace (p, lineCross) (it, hypo)
            in
              Array.update (out, #idx it, SOME (layoutNode
                (#k it, rectOf (mOff, main, lineStart + cOff, cross),
                 kidKnown (#k it))));
              go (ms, cs, os)
            end
        | go _ = ()
    in
      go (withMain, crosses, mainOffsets (p, mainSize) withMain)
    end

  (* ---- entry points ---- *)

  fun borderSize (kid as A { p, ... } : 'a an, w : real) : size =
    { w = w
    , h = clampH (p, case height p of SOME h => h | NONE => contentHeight (kid, w)) }

  fun measure nd =
    let val an as A { maxC, ... } = annotate nd
    in borderSize (an, fitWidth (an, maxC)) end

  fun measureWithin w nd =
    let val an = annotate nd
    in borderSize (an, fitWidth (an, nn w)) end

  fun solveTree { width, height } nd =
    let
      val an as A { p, ... } = annotate nd
      val bw = clampW (p, max0 (nn width - hMargin p))
      val bh = clampH (p, max0 (nn height - vMargin p))
    in
      layoutNode (an, { x = #left (#mar p), y = #top (#mar p), w = bw, h = bh },
                  true)
    end

  fun solve vp nd = Layout.flatten (solveTree vp nd)
end
