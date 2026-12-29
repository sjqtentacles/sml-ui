(* canvas2d.sml

   Implementation of `signature CANVAS2D`.

   A scene is folded into either an `Image.image` (via sml-raster primitives) or
   an SVG string (built directly, reusing `Svg.fmtReal` for every coordinate).
   Transforms are 2x3 affines; in both backends the current transform is BAKED
   into coordinates rather than emitted as a separate transform attribute, which
   keeps the two backends consistent and deterministic. *)

structure Canvas2d :> CANVAS2D =
struct

  type color = Color.rgba
  type rect  = { x : real, y : real, w : real, h : real }

  (* ---- affine transforms: x' = a*x + c*y + e, y' = b*x + d*y + f ---- *)
  type xform = { a : real, b : real, c : real, d : real, e : real, f : real }

  val identity : xform = { a = 1.0, b = 0.0, c = 0.0, d = 1.0, e = 0.0, f = 0.0 }
  fun translate (tx, ty) : xform = { a = 1.0, b = 0.0, c = 0.0, d = 1.0, e = tx, f = ty }
  fun scale (sx, sy) : xform = { a = sx, b = 0.0, c = 0.0, d = sy, e = 0.0, f = 0.0 }
  fun rotate th : xform =
    let val co = Math.cos th and si = Math.sin th
    in { a = co, b = si, c = ~si, d = co, e = 0.0, f = 0.0 } end

  (* compose (m1, m2) = matrix product m1 * m2 (apply m2, then m1). *)
  fun compose (m1 : xform, m2 : xform) : xform =
    { a = #a m1 * #a m2 + #c m1 * #b m2
    , b = #b m1 * #a m2 + #d m1 * #b m2
    , c = #a m1 * #c m2 + #c m1 * #d m2
    , d = #b m1 * #c m2 + #d m1 * #d m2
    , e = #a m1 * #e m2 + #c m1 * #f m2 + #e m1
    , f = #b m1 * #e m2 + #d m1 * #f m2 + #f m1 }

  fun apply (m : xform) (x, y) =
    (#a m * x + #c m * y + #e m, #b m * x + #d m * y + #f m)

  (* the factor by which a transform scales a stroke width: exact for uniform
     scales, the geometric mean of the two axes otherwise *)
  fun widthScale (m : xform) = Math.sqrt (Real.abs (#a m * #d m - #b m * #c m))

  fun axisAligned (m : xform) = Real.== (#b m, 0.0) andalso Real.== (#c m, 0.0)

  (* ---- path + command datatypes ---- *)
  datatype pathseg =
      MoveTo  of real * real
    | LineTo  of real * real
    | QuadTo  of (real * real) * (real * real)
    | CubicTo of (real * real) * (real * real) * (real * real)
    | Close

  datatype cmd =
      Save | Restore
    | SetTransform of xform
    | Transform of xform
    | Fill of { path : pathseg list, color : color }
    | Stroke of { path : pathseg list, color : color, width : real }
    | FillRect of rect * color
    | Text of { x : real, y : real, text : string, color : color, scale : int }
    | Clip of rect

  type scene = cmd list

  val fmtReal = Svg.fmtReal

  (* ---- helpers ---- *)
  (* Round-half-up via floor: unlike Real.round (whose round-to-even tie rule
     can differ across compilers on exact .5 coordinates from bezier
     flattening), floor (x + 0.5) is computed identically on MLton and Poly/ML,
     keeping rasterized pixels byte-identical. Saturates far outside any image
     (2^29) so that no coordinate overflows MLton's 32-bit int. *)
  val farOut = 536870912
  fun iround r =
    if r >= Real.fromInt farOut then farOut
    else if r <= Real.fromInt (~farOut) then ~farOut
    else Real.floor (r + 0.5)

  fun toRgba8 (col : color) : Image.rgba8 =
    let
      val w = Color.pack col   (* 0xRRGGBBAA *)
      fun byteAt sh = Word8.fromInt (Word32.toInt (Word32.andb (Word32.>> (w, sh), 0wxFF)))
    in
      { r = byteAt 0w24, g = byteAt 0w16, b = byteAt 0w8, a = byteAt 0w0 }
    end

  fun minR (a, b) = if a < b then a else b
  fun maxR (a, b) = if a > b then a else b
  fun maxI (a, b) = if a > b then a else b
  fun minI (a, b) = if a < b then a else b

  (* ---- bezier flattening (fixed subdivision -> deterministic) ---- *)
  val flatN = 24

  fun quadPts ((x0, y0), (cx, cy), (ex, ey)) =
    List.tabulate (flatN, fn i =>
      let val t = real (i + 1) / real flatN
          val u = 1.0 - t
      in ( u * u * x0 + 2.0 * u * t * cx + t * t * ex
         , u * u * y0 + 2.0 * u * t * cy + t * t * ey ) end)

  fun cubicPts ((x0, y0), (c1x, c1y), (c2x, c2y), (ex, ey)) =
    List.tabulate (flatN, fn i =>
      let val t = real (i + 1) / real flatN
          val u = 1.0 - t
      in ( u*u*u*x0 + 3.0*u*u*t*c1x + 3.0*u*t*t*c2x + t*t*t*ex
         , u*u*u*y0 + 3.0*u*u*t*c1y + 3.0*u*t*t*c2y + t*t*t*ey ) end)

  type subpath = { pts : (real * real) list, closed : bool }

  (* Flatten a path to its sub-paths, as device-space (transformed) points.
     `MoveTo` starts a sub-path; `Close` ends one and moves the current point
     back to its start, where a segment that follows without a `MoveTo` begins
     the next. A path that does not open with `MoveTo` starts at the first point
     it draws to. *)
  fun flatten (xf : xform) segs : subpath list =
    let
      (* cur: current point; start: where the current sub-path began, NONE
         before any point; acc: its device points so far, reversed *)
      fun flush (closed, [], subs) = subs
        | flush (closed, acc, subs) = { pts = List.rev acc, closed = closed } :: subs
      fun go (_, _, acc, subs) [] = List.rev (flush (false, acc, subs))
        | go (cur, start, acc, subs) (s :: rest) =
            let
              fun draw (new, e) =
                let
                  val acc' = case (acc, start) of
                                 ([], SOME p) => [apply xf p]
                               | _ => acc
                  val start' = case start of NONE => SOME (hd new) | _ => start
                in go (e, start', List.revAppend (List.map (apply xf) new, acc'), subs) rest end
            in
              case s of
                  MoveTo p => go (p, SOME p, [apply xf p], flush (false, acc, subs)) rest
                | LineTo p => draw ([p], p)
                | QuadTo (c, e) => draw (quadPts (cur, c, e), e)
                | CubicTo (c1, c2, e) => draw (cubicPts (cur, c1, c2, e), e)
                | Close =>
                    go (Option.getOpt (start, cur), start, [], flush (true, acc, subs)) rest
            end
    in
      go ((0.0, 0.0), NONE, [], []) segs
    end

  (* ---- clip rect: inclusive int bounds ---- *)
  type bounds = { x0 : int, y0 : int, x1 : int, y1 : int }

  fun intersectB (p : bounds, q : bounds) : bounds =
    { x0 = maxI (#x0 p, #x0 q), y0 = maxI (#y0 p, #y0 q)
    , x1 = minI (#x1 p, #x1 q), y1 = minI (#y1 p, #y1 q) }

  (* device int bounds of a transformed (axis-aligned) rect *)
  fun rectBounds (xf : xform) ({ x, y, w, h } : rect) : bounds =
    let
      val pts = List.map (apply xf) [ (x, y), (x + w, y), (x + w, y + h), (x, y + h) ]
      val xs = List.map #1 pts and ys = List.map #2 pts
      val minx = List.foldl minR (hd xs) (tl xs)
      val maxx = List.foldl maxR (hd xs) (tl xs)
      val miny = List.foldl minR (hd ys) (tl ys)
      val maxy = List.foldl maxR (hd ys) (tl ys)
    in
      { x0 = iround minx, y0 = iround miny, x1 = iround maxx - 1, y1 = iround maxy - 1 }
    end

  (* ---- built-in 5x7 bitmap font ---- *)
  fun glyphData c =
    case c of
        #" " => SOME ("....." ^ "....." ^ "....." ^ "....." ^ "....." ^ "....." ^ ".....")
      | #"A" => SOME (".###." ^ "#...#" ^ "#...#" ^ "#####" ^ "#...#" ^ "#...#" ^ "#...#")
      | #"B" => SOME ("####." ^ "#...#" ^ "#...#" ^ "####." ^ "#...#" ^ "#...#" ^ "####.")
      | #"C" => SOME (".###." ^ "#...#" ^ "#...." ^ "#...." ^ "#...." ^ "#...#" ^ ".###.")
      | #"D" => SOME ("###.." ^ "#..#." ^ "#...#" ^ "#...#" ^ "#...#" ^ "#..#." ^ "###..")
      | #"E" => SOME ("#####" ^ "#...." ^ "#...." ^ "####." ^ "#...." ^ "#...." ^ "#####")
      | #"F" => SOME ("#####" ^ "#...." ^ "#...." ^ "####." ^ "#...." ^ "#...." ^ "#....")
      | #"G" => SOME (".###." ^ "#...#" ^ "#...." ^ "#.###" ^ "#...#" ^ "#...#" ^ ".###.")
      | #"H" => SOME ("#...#" ^ "#...#" ^ "#...#" ^ "#####" ^ "#...#" ^ "#...#" ^ "#...#")
      | #"I" => SOME (".###." ^ "..#.." ^ "..#.." ^ "..#.." ^ "..#.." ^ "..#.." ^ ".###.")
      | #"J" => SOME ("..###" ^ "...#." ^ "...#." ^ "...#." ^ "#..#." ^ "#..#." ^ ".##..")
      | #"K" => SOME ("#...#" ^ "#..#." ^ "#.#.." ^ "##..." ^ "#.#.." ^ "#..#." ^ "#...#")
      | #"L" => SOME ("#...." ^ "#...." ^ "#...." ^ "#...." ^ "#...." ^ "#...." ^ "#####")
      | #"M" => SOME ("#...#" ^ "##.##" ^ "#.#.#" ^ "#.#.#" ^ "#...#" ^ "#...#" ^ "#...#")
      | #"N" => SOME ("#...#" ^ "#...#" ^ "##..#" ^ "#.#.#" ^ "#..##" ^ "#...#" ^ "#...#")
      | #"O" => SOME (".###." ^ "#...#" ^ "#...#" ^ "#...#" ^ "#...#" ^ "#...#" ^ ".###.")
      | #"P" => SOME ("####." ^ "#...#" ^ "#...#" ^ "####." ^ "#...." ^ "#...." ^ "#....")
      | #"Q" => SOME (".###." ^ "#...#" ^ "#...#" ^ "#...#" ^ "#.#.#" ^ "#..#." ^ ".##.#")
      | #"R" => SOME ("####." ^ "#...#" ^ "#...#" ^ "####." ^ "#.#.." ^ "#..#." ^ "#...#")
      | #"S" => SOME (".###." ^ "#...#" ^ "#...." ^ ".###." ^ "....#" ^ "#...#" ^ ".###.")
      | #"T" => SOME ("#####" ^ "..#.." ^ "..#.." ^ "..#.." ^ "..#.." ^ "..#.." ^ "..#..")
      | #"U" => SOME ("#...#" ^ "#...#" ^ "#...#" ^ "#...#" ^ "#...#" ^ "#...#" ^ ".###.")
      | #"V" => SOME ("#...#" ^ "#...#" ^ "#...#" ^ "#...#" ^ "#...#" ^ ".#.#." ^ "..#..")
      | #"W" => SOME ("#...#" ^ "#...#" ^ "#...#" ^ "#.#.#" ^ "#.#.#" ^ "##.##" ^ "#...#")
      | #"X" => SOME ("#...#" ^ "#...#" ^ ".#.#." ^ "..#.." ^ ".#.#." ^ "#...#" ^ "#...#")
      | #"Y" => SOME ("#...#" ^ "#...#" ^ ".#.#." ^ "..#.." ^ "..#.." ^ "..#.." ^ "..#..")
      | #"Z" => SOME ("#####" ^ "....#" ^ "...#." ^ "..#.." ^ ".#..." ^ "#...." ^ "#####")
      | #"0" => SOME (".###." ^ "#...#" ^ "#..##" ^ "#.#.#" ^ "##..#" ^ "#...#" ^ ".###.")
      | #"1" => SOME ("..#.." ^ ".##.." ^ "..#.." ^ "..#.." ^ "..#.." ^ "..#.." ^ ".###.")
      | #"2" => SOME (".###." ^ "#...#" ^ "....#" ^ "...#." ^ "..#.." ^ ".#..." ^ "#####")
      | #"3" => SOME ("#####" ^ "...#." ^ "..#.." ^ "...#." ^ "....#" ^ "#...#" ^ ".###.")
      | #"4" => SOME ("...#." ^ "..##." ^ ".#.#." ^ "#..#." ^ "#####" ^ "...#." ^ "...#.")
      | #"5" => SOME ("#####" ^ "#...." ^ "####." ^ "....#" ^ "....#" ^ "#...#" ^ ".###.")
      | #"6" => SOME (".###." ^ "#...#" ^ "#...." ^ "####." ^ "#...#" ^ "#...#" ^ ".###.")
      | #"7" => SOME ("#####" ^ "....#" ^ "...#." ^ "..#.." ^ ".#..." ^ ".#..." ^ ".#...")
      | #"8" => SOME (".###." ^ "#...#" ^ "#...#" ^ ".###." ^ "#...#" ^ "#...#" ^ ".###.")
      | #"9" => SOME (".###." ^ "#...#" ^ "#...#" ^ ".####" ^ "....#" ^ "#...#" ^ ".###.")
      | #"-" => SOME ("....." ^ "....." ^ "....." ^ "#####" ^ "....." ^ "....." ^ ".....")
      | #"." => SOME ("....." ^ "....." ^ "....." ^ "....." ^ "....." ^ ".##.." ^ ".##..")
      | #":" => SOME ("....." ^ ".##.." ^ ".##.." ^ "....." ^ ".##.." ^ ".##.." ^ ".....")
      | _ => NONE

  fun foldChar c =
    if Char.isLower c then Char.toUpper c else c

  (* ---- raster backend ---- *)
  fun fillRectClipped img (clip : bounds) (left, top, right, bot) col8 =
    (* left..right, top..bot inclusive, clipped to `clip` *)
    let
      val l = maxI (left, #x0 clip)  and t = maxI (top, #y0 clip)
      val r = minI (right, #x1 clip) and b = minI (bot, #y1 clip)
    in
      if r < l orelse b < t then img
      else Raster.fillRect img { x = l, y = t, w = r - l + 1, h = b - t + 1 } col8
    end

  fun drawGlyph img clip (gx, gy) scale col8 rows =
    let
      fun row (ri, img) =
        let
          fun col (ci, img) =
            if String.sub (rows, ri * 5 + ci) = #"#" then
              fillRectClipped img clip
                (gx + ci * scale, gy + ri * scale,
                 gx + ci * scale + scale - 1, gy + ri * scale + scale - 1) col8
            else img
          fun loopC (ci, img) = if ci >= 5 then img else loopC (ci + 1, col (ci, img))
        in loopC (0, img) end
      fun loopR (ri, img) = if ri >= 7 then img else loopR (ri + 1, row (ri, img))
    in loopR (0, img) end

  fun textRaster img clip (xf : xform) { x, y, text, color, scale } =
    let
      val (ox0, oy0) = apply xf (x, y)
      val ox = iround ox0 and oy = iround oy0
      val col8 = toRgba8 color
      val sc = maxI (1, scale)
      fun loop img (cx, cy) [] = img
        | loop img (cx, cy) (c :: cs) =
            if c = #"\n" then loop img (ox, cy + 8 * sc) cs
            else
              (case glyphData (foldChar c) of
                   SOME rows => loop (drawGlyph img clip (cx, cy) sc col8 rows)
                                     (cx + 6 * sc, cy) cs
                 | NONE => loop img (cx + 6 * sc, cy) cs)
    in loop img (ox, oy) (String.explode text) end

  (* Run `draw` with a span painter over a mutable copy of the image. A span is
     pixels l..r of row y, which must lie inside the image. *)
  fun paint ({ width, height, data } : Image.image) ({ r, g, b, a } : Image.rgba8) draw =
    let
      val arr = Word8Array.tabulate (Word8Vector.length data,
                                     fn i => Word8Vector.sub (data, i))
      fun span (l, rt, y) =
        if l > rt then ()
        else
          let val off = 4 * (y * width + l)
          in
            Word8Array.update (arr, off, r);
            Word8Array.update (arr, off + 1, g);
            Word8Array.update (arr, off + 2, b);
            Word8Array.update (arr, off + 3, a);
            span (l + 1, rt, y)
          end
      val () = draw span
    in { width = width, height = height, data = Word8Array.vector arr } : Image.image end

  (* Even-odd fill of closed polygons in device space, restricted to `clip`
     (which lies inside the image). A pixel is painted when its centre is
     inside, a centre on the left or top edge counting as outside and one on
     the right or bottom edge as inside; for an axis-aligned rectangle that is
     exactly what FillRect paints. Only rows and columns of `clip` are visited,
     and coordinates stay real until clamped to it. *)
  fun fillPolys img (clip : bounds) polys col8 =
    let
      (* i with lo <= i <= hi: the pixel edge nearest r, clamped *)
      fun edgeIn (lo, hi) r =
        if r <= Real.fromInt lo then lo
        else if r >= Real.fromInt hi then hi
        else iround r
      (* non-horizontal edges, upper end first *)
      fun edge ((x0, y0), (x1, y1)) : (real * real * real * real) list =
        if y0 < y1 then [(x0, y0, x1, y1)]
        else if y1 < y0 then [(x1, y1, x0, y0)]
        else []
      fun edges [] = []
        | edges (first :: rest) =
            let
              fun go (p, []) = edge (p, first)
                | go (p, q :: qs) = edge (p, q) @ go (q, qs)
            in go (first, rest) end
      val es = List.concat (List.map edges polys)
      fun insert (x : real, []) = [x]
        | insert (x, y :: ys) = if x <= y then x :: y :: ys else y :: insert (x, ys)
      fun crossings yc =
        List.foldl
          (fn ((x0, y0, x1, y1), acc) =>
             if y0 < yc andalso yc <= y1
             then insert (x0 + (yc - y0) * (x1 - x0) / (y1 - y0), acc)
             else acc)
          [] es
      val cols = (#x0 clip, #x1 clip + 1)
      val rows = (#y0 clip, #y1 clip + 1)
    in
      if null es orelse #x1 clip < #x0 clip orelse #y1 clip < #y0 clip then img
      else
        let
          val top = edgeIn rows (List.foldl (fn ((_, y, _, _), m) => minR (y, m)) (#2 (hd es)) es)
          val bot = edgeIn rows (List.foldl (fn ((_, _, _, y), m) => maxR (y, m)) (#4 (hd es)) es)
        in
          if top >= bot then img
          else paint img col8 (fn span =>
            let
              fun spans (y, a :: b :: more) =
                    (span (edgeIn cols a, edgeIn cols b - 1, y); spans (y, more))
                | spans _ = ()
              fun scan y =
                if y >= bot then ()
                else (spans (y, crossings (Real.fromInt y + 0.5)); scan (y + 1))
            in scan top end)
        end
    end

  fun fillPathRaster img (xf : xform) clip path col8 =
    fillPolys img clip (List.map #pts (flatten xf path)) col8

  (* The part of a segment within the box, or NONE. It is cut along one axis,
     then the other. A cut end lies exactly on the box edge and is measured from
     the nearer end point, so a level or upright line stays in place however
     long it is. *)
  fun clipSegment (lx, ly, hx, hy) (p, q) =
    let
      (* keep the part whose first coordinate is in lo..hi *)
      fun cut (lo, hi) (a as (a0, a1), b as (b0, b1)) =
        if maxR (a0, b0) < lo orelse minR (a0, b0) > hi then NONE
        else
          let
            fun at c =
              let val (n0, n1) = if Real.abs (c - a0) <= Real.abs (c - b0) then a else b
              in (c, n1 + (c - n0) / (b0 - a0) * (b1 - a1)) end
            fun fit (e as (c, _)) = if c < lo then at lo else if c > hi then at hi else e
          in SOME (fit a, fit b) end
      fun swap (x : real, y : real) = (y, x)
    in
      case cut (lx, hx) (p, q) of
          NONE => NONE
        | SOME (p, q) =>
            Option.map (fn (p, q) => (swap p, swap q)) (cut (ly, hy) (swap p, swap q))
    end

  fun strokePathRaster img (xf : xform) path col8 width =
    let
      val { width = iw, height = ih, ... } = img
      (* Bresenham lines stamped with a w x w square: from the pixel w div 2 up
         and left of the line to the one (w - 1) div 2 down and right. *)
      (* 1E~9: a rotation scales by 1 only up to rounding, which must not turn
         a width of 2.5 into 2 *)
      val w = maxI (1, minI (134217728, iround (width * widthScale xf + 1E~9)))
      val lead = w div 2
      val trail = (w - 1) div 2
      (* Segments are cut to a box well outside the image, so that a line costs
         no more for running far off it. Cutting can move the line by a pixel,
         which only those reaching past the box see. *)
      val margin = Real.fromInt (w + 4096)
      val box = (~margin, ~margin, Real.fromInt iw + margin, Real.fromInt ih + margin)
      fun stamp span (x, y) =
        let
          val l = maxI (0, x - lead) and r = minI (iw - 1, x + trail)
          val bot = minI (ih - 1, y + trail)
          fun rows j = if j > bot then () else (span (l, r, j); rows (j + 1))
        in rows (maxI (0, y - lead)) end
      fun line span ((x0, y0), (x1, y1)) =
        let
          val dx = abs (x1 - x0) and dy = abs (y1 - y0)
          val sx = if x0 < x1 then 1 else ~1
          val sy = if y0 < y1 then 1 else ~1
          fun loop (x, y, err) =
            ( stamp span (x, y)
            ; if x = x1 andalso y = y1 then ()
              else
                let
                  val e2 = 2 * err
                  val (x', err1) = if e2 > ~dy then (x + sx, err - dy) else (x, err)
                  val (y', err2) = if e2 < dx then (y + sy, err1 + dx) else (y, err1)
                in loop (x', y', err2) end )
        in loop (x0, y0, dx - dy) end
      fun pixel (x, y) = (iround x, iround y)
      fun seg span s =
        case clipSegment box s of
            NONE => ()
          | SOME (p, q) => line span (pixel p, pixel q)
      fun walk span (a :: (rest as b :: _)) = (seg span (a, b); walk span rest)
        | walk _ _ = ()
      fun subpath span ({ pts, closed } : subpath) =
        ( walk span pts
        ; case pts of
              first :: _ :: _ => if closed then seg span (List.last pts, first) else ()
            | _ => () )                       (* a lone point draws no segment *)
    in
      paint img col8 (fn span => List.app (subpath span) (flatten xf path))
    end

  fun fillRectRaster img (xf : xform) clip (r : rect) col8 =
    if axisAligned xf then
      let val { x0, y0, x1, y1 } = rectBounds xf r
      in fillRectClipped img clip (x0, y0, x1, y1) col8 end
    else
      let
        val { x, y, w, h } = r
        val pts = List.map (apply xf)
                    [ (x, y), (x + w, y), (x + w, y + h), (x, y + h) ]
      in fillPolys img clip [pts] col8 end

  fun toImage { width, height, background } scene =
    let
      val bg8 = toRgba8 background
      val full : bounds = { x0 = 0, y0 = 0, x1 = width - 1, y1 = height - 1 }
      fun step (cmd, (img, xf, clip, stk)) =
        case cmd of
            Save => (img, xf, clip, (xf, clip) :: stk)
          | Restore =>
              (case stk of
                   (x, c) :: r => (img, x, c, r)
                 | [] => (img, xf, clip, stk))
          | SetTransform t => (img, t, clip, stk)
          | Transform t => (img, compose (xf, t), clip, stk)
          | Clip r => (img, xf, intersectB (clip, rectBounds xf r), stk)
          | FillRect (r, col) => (fillRectRaster img xf clip r (toRgba8 col), xf, clip, stk)
          | Fill { path, color } => (fillPathRaster img xf full path (toRgba8 color), xf, clip, stk)
          | Stroke { path, color, width } =>
              (strokePathRaster img xf path (toRgba8 color) width, xf, clip, stk)
          | Text t => (textRaster img clip xf t, xf, clip, stk)
      val (img, _, _, _) =
        List.foldl step (Raster.blank (width, height) bg8, identity, full, []) scene
    in img end

  (* ---- SVG backend ---- *)
  fun pathD close pts =
    case pts of
        [] => ""
      | (x0, y0) :: rest =>
          "M " ^ fmtReal x0 ^ " " ^ fmtReal y0
          ^ String.concat (List.map (fn (x, y) => " L " ^ fmtReal x ^ " " ^ fmtReal y) rest)
          ^ (if close then " Z" else "")

  fun rectSvg (xf : xform) ({ x, y, w, h } : rect) col =
    if axisAligned xf then
      let
        val (x0, y0) = apply xf (x, y)
        val (x1, y1) = apply xf (x + w, y + h)
        val lx = minR (x0, x1) and ly = minR (y0, y1)
        val ww = Real.abs (x1 - x0) and hh = Real.abs (y1 - y0)
      in
        "<rect x=\"" ^ fmtReal lx ^ "\" y=\"" ^ fmtReal ly
        ^ "\" width=\"" ^ fmtReal ww ^ "\" height=\"" ^ fmtReal hh
        ^ "\" fill=\"" ^ Color.toHex col ^ "\"/>"
      end
    else
      let
        val pts = List.map (apply xf) [ (x, y), (x + w, y), (x + w, y + h), (x, y + h) ]
      in
        "<path d=\"" ^ pathD true pts ^ "\" fill=\"" ^ Color.toHex col ^ "\"/>"
      end

  fun pathsD closes subs = String.concatWith " " (List.map (fn s => pathD (closes s) (#pts s)) subs)

  (* the raster fill is even-odd; SVG's default rule is not *)
  fun fillSvg (xf : xform) path col =
    "<path d=\"" ^ pathsD (fn _ : subpath => true) (flatten xf path)
    ^ "\" fill=\"" ^ Color.toHex col ^ "\" fill-rule=\"evenodd\"/>"

  fun strokeSvg (xf : xform) path col width =
    "<path d=\"" ^ pathsD #closed (flatten xf path)
    ^ "\" fill=\"none\" stroke=\"" ^ Color.toHex col
    ^ "\" stroke-width=\"" ^ fmtReal (width * widthScale xf) ^ "\"/>"

  fun textSvg (xf : xform) { x, y, text, color, scale } =
    let
      val (ox, oy) = apply xf (x, y)
      fun esc s =
        String.translate
          (fn #"&" => "&amp;" | #"<" => "&lt;" | #">" => "&gt;" | c => String.str c) s
    in
      "<text x=\"" ^ fmtReal ox ^ "\" y=\"" ^ fmtReal oy
      ^ "\" font-family=\"monospace\" font-size=\"" ^ Int.toString (7 * maxI (1, scale))
      ^ "\" fill=\"" ^ Color.toHex color ^ "\">" ^ esc text ^ "</text>"
    end

  fun toSvg { width, height } scene =
    let
      (* as toImage does *)
      val () = if width < 0 orelse height < 0
               then raise Image.Image "negative dimension" else ()
      fun step (cmd, (xf, stk, acc)) =
        case cmd of
            Save => (xf, xf :: stk, acc)
          | Restore => (case stk of x :: r => (x, r, acc) | [] => (xf, stk, acc))
          | SetTransform t => (t, stk, acc)
          | Transform t => (compose (xf, t), stk, acc)
          | Clip _ => (xf, stk, acc)
          | FillRect (r, col) => (xf, stk, rectSvg xf r col :: acc)
          | Fill { path, color } => (xf, stk, fillSvg xf path color :: acc)
          | Stroke { path, color, width } => (xf, stk, strokeSvg xf path color width :: acc)
          | Text t => (xf, stk, textSvg xf t :: acc)
      val (_, _, acc) = List.foldl step (identity, [], []) scene
      val lines = List.rev acc
      val w = Int.toString width and h = Int.toString height
      val header =
        "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"" ^ w
        ^ "\" height=\"" ^ h ^ "\" viewBox=\"0 0 " ^ w ^ " " ^ h ^ "\">"
      val body = String.concat (List.map (fn l => "\n  " ^ l) lines)
    in
      header ^ body ^ "\n</svg>"
    end
end
