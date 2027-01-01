(* svg.sml

   Implementation of `signature SVG`. The serializer is a direct indenting
   writer: it hands the document to an output function piece by piece, writing
   a newline and the indentation before each element that starts a line.
   Every tag is built (and so validated) as one string before it is written.

   References: XML 1.0 (Fifth Edition) for names, character data, comments and
   CDATA sections; SVG 1.1 (Second Edition) section 7 for transforms, section 8
   for path data, section 9 for the basic shapes and section 13 for
   gradients. *)

structure Svg :> SVG =
struct

  exception Invalid of string

  type attr = string * string

  datatype el =
      Rect   of { x : real, y : real, width : real, height : real
                , attrs : attr list }
    | Circle of { cx : real, cy : real, r : real, attrs : attr list }
    | Line   of { x1 : real, y1 : real, x2 : real, y2 : real
                , attrs : attr list }
    | Path   of string
    | Group  of el list
    | Text   of { x : real, y : real, text : string, attrs : attr list }
    | Node   of { tag : string, attrs : attr list, children : el list }
    | Chars  of string
    | CData  of string
    | Comment of string
    | Raw    of string

  (* ---- numeric formatting (deterministic across compilers) ---- *)

  fun fmtRealPrec prec r =
    if prec < 0 orelse prec > 20 then
      raise Invalid "precision is not between 0 and 20"
    else if not (Real.isFinite r) then raise Invalid "number is not finite"
    else
    let
      (* Fixed precision avoids scientific notation and the GEN-format
         differences between MLton and Poly/ML. Work on the magnitude so the
         sign is handled explicitly (and never as SML's "~"). *)
      val s = Real.fmt (StringCvt.FIX (SOME prec)) (Real.abs r)
      val (intPart, fracPart) =
        case String.fields (fn c => c = #".") s of
            a :: b :: _ => (a, b)
          | [a] => (a, "")
          | [] => ("0", "")
      (* Drop trailing zeros from the fractional digits, but keep at least one
         so the result always contains a decimal point. *)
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

  fun fmtReal r = fmtRealPrec 6 r

  (* As fmtRealPrec, but a whole number has no ".0": used in the document
     header, where `width="200"` is the established output. *)
  fun fmtNum prec r =
    let val s = fmtRealPrec prec r
    in if String.isSuffix ".0" s then String.substring (s, 0, size s - 2) else s end

  (* Cosine and sine of an angle in degrees, exact at multiples of 90 so that
     quarter turns do not leave 6E~17 where a zero belongs. *)
  fun cosSin deg =
    let
      val q = Real.rem (deg, 360.0)
      val q = if q < 0.0 then q + 360.0 else q
    in
      if Real.== (q, 0.0) then (1.0, 0.0)
      else if Real.== (q, 90.0) then (0.0, 1.0)
      else if Real.== (q, 180.0) then (~1.0, 0.0)
      else if Real.== (q, 270.0) then (0.0, ~1.0)
      else let val a = deg * Math.pi / 180.0 in (Math.cos a, Math.sin a) end
    end

  (* ---- transforms (SVG 1.1 sections 7.4 to 7.6) ---- *)

  structure Transform =
  struct
    type matrix = real * real * real * real * real * real

    datatype t =
        Translate of real * real
      | Scale of real * real
      | Rotate of real
      | RotateAbout of real * real * real
      | SkewX of real
      | SkewY of real
      | Matrix of matrix

    fun call name args =
      name ^ "(" ^ String.concatWith "," (List.map fmtReal args) ^ ")"

    fun one t =
      case t of
          Translate (x, y) => call "translate" [x, y]
        | Scale (x, y) => call "scale" [x, y]
        | Rotate a => call "rotate" [a]
        | RotateAbout (a, cx, cy) => call "rotate" [a, cx, cy]
        | SkewX a => call "skewX" [a]
        | SkewY a => call "skewY" [a]
        | Matrix (a, b, c, d, e, f) => call "matrix" [a, b, c, d, e, f]

    fun toString ts = String.concatWith " " (List.map one ts)

    val identity : matrix = (1.0, 0.0, 0.0, 1.0, 0.0, 0.0)

    (* The tangent has no value at an odd multiple of 90 degrees, where
       [cosSin] gives a cosine of exactly zero. *)
    fun tanDeg a =
      let val (c, s) = cosSin a
      in
        if Real.== (c, 0.0) then
          raise Invalid "skew angle is an odd multiple of 90 degrees"
        else s / c
      end

    fun rotation (a, cx, cy) : matrix =
      let val (c, s) = cosSin a
      in (c, s, ~s, c, cx - c * cx + s * cy, cy - s * cx - c * cy) end

    fun matrixOf t : matrix =
      case t of
          Translate (x, y) => (1.0, 0.0, 0.0, 1.0, x, y)
        | Scale (x, y) => (x, 0.0, 0.0, y, 0.0, 0.0)
        | Rotate a => rotation (a, 0.0, 0.0)
        | RotateAbout r => rotation r
        | SkewX a => (1.0, 0.0, tanDeg a, 1.0, 0.0, 0.0)
        | SkewY a => (1.0, tanDeg a, 0.0, 1.0, 0.0, 0.0)
        | Matrix m => m

    fun compose ((a1, b1, c1, d1, e1, f1) : matrix,
                 (a2, b2, c2, d2, e2, f2) : matrix) : matrix =
      ( a1 * a2 + c1 * b2, b1 * a2 + d1 * b2
      , a1 * c2 + c1 * d2, b1 * c2 + d1 * d2
      , a1 * e2 + c1 * f2 + e1, b1 * e2 + d1 * f2 + f1 )

    fun toMatrix ts =
      List.foldl (fn (t, m) => compose (m, matrixOf t)) identity ts

    fun invert ((a, b, c, d, e, f) : matrix) : matrix option =
      let val det = a * d - b * c
      in
        if Real.== (det, 0.0) orelse not (Real.isFinite det) then NONE
        else SOME ( d / det, ~b / det, ~c / det, a / det
                  , (c * f - d * e) / det, (b * e - a * f) / det )
      end

    fun applyMatrix ((a, b, c, d, e, f) : matrix) (x : real, y : real) =
      (a * x + c * y + e, b * x + d * y + f)

    fun apply ts p = applyMatrix (toMatrix ts) p
  end

  (* ---- path data (SVG 1.1 section 8.3) ---- *)

  structure PathData =
  struct
    type pt = real * real

    datatype cmd =
        MoveTo of pt
      | LineTo of pt
      | HLineTo of real
      | VLineTo of real
      | CubicTo of pt * pt * pt
      | SmoothCubicTo of pt * pt
      | QuadTo of pt * pt
      | SmoothQuadTo of pt
      | ArcTo of { rx : real, ry : real, rotation : real
                 , largeArc : bool, sweep : bool, to : pt }
      | Close

    type seg = { rel : bool, cmd : cmd }

    fun abs cmd : seg = { rel = false, cmd = cmd }
    fun rel cmd : seg = { rel = true, cmd = cmd }

    fun toStringPrec prec (segs : seg list) =
      let
        val num = fmtRealPrec prec
        val _ = num 0.0   (* reject a bad precision even when no number is written *)
        (* SVG 1.1 section 8.3.9: path data is empty or starts with a moveto,
           and the radii of an arc are non-negative numbers. *)
        val () =
          case segs of
              [] => ()
            | { cmd = MoveTo _, ... } :: _ => ()
            | _ => raise Invalid "path data does not start with MoveTo"
        fun radius r =
          if r < 0.0 then raise Invalid "negative arc radius" else num r
        fun flag b = if b then "1" else "0"
        fun pts ps =
          String.concatWith " " (List.map (fn (x, y) => num x ^ " " ^ num y) ps)
        (* the upper-case letter and the arguments *)
        fun parts cmd =
          case cmd of
              MoveTo p => (#"M", pts [p])
            | LineTo p => (#"L", pts [p])
            | HLineTo x => (#"H", num x)
            | VLineTo y => (#"V", num y)
            | CubicTo (a, b, c) => (#"C", pts [a, b, c])
            | SmoothCubicTo (a, b) => (#"S", pts [a, b])
            | QuadTo (a, b) => (#"Q", pts [a, b])
            | SmoothQuadTo p => (#"T", pts [p])
            | ArcTo { rx, ry, rotation, largeArc, sweep, to } =>
                (#"A", String.concatWith " "
                         [ radius rx, radius ry, num rotation, flag largeArc
                         , flag sweep, pts [to] ])
            | Close => (#"Z", "")
        fun one ({ rel, cmd } : seg) =
          let val (letter, args) = parts cmd
          in String.str (if rel then Char.toLower letter else letter) ^ args end
      in
        String.concatWith " " (List.map one segs)
      end

    fun toString segs = toStringPrec 6 segs

    fun polyline [] = []
      | polyline (p :: ps) = abs (MoveTo p) :: List.map (abs o LineTo) ps

    fun polygon [] = []
      | polygon ps = polyline ps @ [abs Close]

    (* SVG 1.1 section 9.2: the outline of a <rect>. *)
    fun rect { x, y, width, height } : seg list =
      [ abs (MoveTo (x, y)), abs (HLineTo (x + width))
      , abs (VLineTo (y + height)), abs (HLineTo x), abs Close ]

    fun corner (rx, ry) p =
      abs (ArcTo { rx = rx, ry = ry, rotation = 0.0, largeArc = false
                 , sweep = true, to = p })

    fun roundedRect { x, y, width, height, rx, ry } : seg list =
      let
        val rx = Real.min (rx, width / 2.0)
        val ry = Real.min (ry, height / 2.0)
        val r = x + width
        val b = y + height
      in
        if not (rx > 0.0 andalso ry > 0.0) then
          rect { x = x, y = y, width = width, height = height }
        else
          [ abs (MoveTo (x + rx, y))
          , abs (HLineTo (r - rx)), corner (rx, ry) (r, y + ry)
          , abs (VLineTo (b - ry)), corner (rx, ry) (r - rx, b)
          , abs (HLineTo (x + rx)), corner (rx, ry) (x, b - ry)
          , abs (VLineTo (y + ry)), corner (rx, ry) (x + rx, y)
          , abs Close ]
      end

    fun halfArc (rx, ry) p =
      abs (ArcTo { rx = rx, ry = ry, rotation = 0.0, largeArc = true
                 , sweep = true, to = p })

    fun ellipse { cx, cy, rx, ry } : seg list =
      [ abs (MoveTo (cx + rx, cy))
      , halfArc (rx, ry) (cx - rx, cy), halfArc (rx, ry) (cx + rx, cy)
      , abs Close ]

    fun circle { cx, cy, r } = ellipse { cx = cx, cy = cy, rx = r, ry = r }

    (* An arc whose end point is written with the same digits as its start
       point draws nothing (SVG 1.1 F.6.2), which is what a single ArcTo of
       almost a full turn comes to. So beyond three quarters of a turn the arc
       is written as two halves, whose end points are far apart at any
       precision. The half-way point of a whole circle is the antipode of the
       start, which needs no second angle. *)
    fun arc { cx, cy, r, startDeg, endDeg } : seg list =
      if r < 0.0 then raise Invalid "negative arc radius"
      else
      let
        fun at deg : pt =
          let val (c, s) = cosSin deg in (cx + r * c, cy + r * s) end
        val (c0, s0) = cosSin startDeg
        val first : pt = (cx + r * c0, cy + r * s0)
        val opposite : pt = (cx - r * c0, cy - r * s0)
        val delta = endDeg - startDeg
        val sweep = delta > 0.0
        fun to (large, p) =
          abs (ArcTo { rx = r, ry = r, rotation = 0.0, largeArc = large
                     , sweep = sweep, to = p })
        val start = abs (MoveTo first)
      in
        if Real.== (delta, 0.0) then [start]
        else if Real.abs delta >= 360.0 then
          [start, to (false, opposite), to (false, first)]
        else if Real.abs delta > 270.0 then
          [ start, to (false, at (startDeg + delta / 2.0))
          , to (false, at endDeg) ]
        else [start, to (Real.abs delta > 180.0, at endDeg)]
      end
  end

  (* ---- XML escaping ---- *)

  (* XML 1.0 (2.2) has no way to write control characters other than tab,
     newline and carriage return, not even as character references. *)
  fun checkChars s =
    CharVector.appi
      (fn (i, c) =>
         if c < #" " andalso c <> #"\t" andalso c <> #"\n" andalso c <> #"\r"
         then raise Invalid ("control character " ^ Int.toString (Char.ord c)
                             ^ " at offset " ^ Int.toString i)
         else ())
      s

  (* What [checkChars] leaves unchecked, so that `toString` keeps accepting
     every string it used to: whether the bytes are UTF-8. [badByte] gives the
     offset of the first byte that does not start a well-formed sequence
     (RFC 3629 section 4: no overlong forms, no surrogates, nothing above
     U+10FFFF), or that starts U+FFFE or U+FFFF, which are not in the Char
     production of XML 1.0 (2.2) and cannot be written as references
     either. *)
  fun badByte s : (int * string) option =
    let
      val n = size s
      fun b i = Char.ord (String.sub (s, i))
      fun within (i, lo, hi) = i < n andalso b i >= lo andalso b i <= hi
      fun tail i = within (i, 128, 191)
      fun bad i = SOME (i, "invalid UTF-8")
      fun go i =
        if i >= n then NONE
        else
          let val c = b i
          in
            if c < 128 then go (i + 1)
            else if c >= 194 andalso c <= 223 then
              if tail (i + 1) then go (i + 2) else bad i
            else if c = 224 then three (i, 160, 191)
            else if c = 237 then three (i, 128, 159)
            else if c >= 225 andalso c <= 239 then three (i, 128, 191)
            else if c = 240 then four (i, 144, 191)
            else if c >= 241 andalso c <= 243 then four (i, 128, 191)
            else if c = 244 then four (i, 128, 143)
            else bad i
          end
      and three (i, lo, hi) =
        if within (i + 1, lo, hi) andalso tail (i + 2) then
          if b i = 239 andalso b (i + 1) = 191 andalso b (i + 2) >= 190 then
            SOME (i, if b (i + 2) = 190 then "U+FFFE" else "U+FFFF")
          else go (i + 3)
        else bad i
      and four (i, lo, hi) =
        if within (i + 1, lo, hi) andalso tail (i + 2) andalso tail (i + 3)
        then go (i + 4)
        else bad i
    in
      go 0
    end

  fun validString s = not (isSome (badByte s))

  (* A reader turns a literal CR into LF, and a literal tab, LF or CR in an
     attribute value into a space; character references are left alone. *)
  fun escapeText s =
    (checkChars s; String.translate
      (fn #"&" => "&amp;"
        | #"<" => "&lt;"
        | #">" => "&gt;"
        | #"\r" => "&#13;"
        | c => String.str c)
      s)

  fun escapeAttr s =
    (checkChars s; String.translate
      (fn #"&" => "&amp;"
        | #"<" => "&lt;"
        | #">" => "&gt;"
        | #"\"" => "&quot;"
        | #"\t" => "&#9;"
        | #"\n" => "&#10;"
        | #"\r" => "&#13;"
        | c => String.str c)
      s)

  (* XML 1.0 (2.5): a comment may not contain "--" or end in "-". *)
  fun comment s =
    ( checkChars s
    ; if String.isSubstring "--" s then
        raise Invalid "comment contains \"--\""
      else if String.isSuffix "-" s then raise Invalid "comment ends in \"-\""
      else "<!--" ^ s ^ "-->" )

  (* XML 1.0 (2.7): a CDATA section ends at the first "]]>", so one inside the
     data is split: "]]" closes a section and ">" starts the next. A literal CR
     would be read back as LF, and cannot be written as a reference here, so
     it is moved out of the section. *)
  fun cdata s =
    let
      val n = size s
      fun go (i, start, acc) =
        if i >= n then String.concat (List.rev (String.extract (s, start, NONE) :: acc))
        else if String.sub (s, i) = #"\r" then
          go (i + 1, i + 1,
              "]]>&#13;<![CDATA[" :: String.substring (s, start, i - start) :: acc)
        else if i + 2 < n andalso String.substring (s, i, 3) = "]]>" then
          go (i + 2, i + 2,
              "]]><![CDATA[" :: String.substring (s, start, i + 2 - start) :: acc)
        else go (i + 1, start, acc)
    in
      checkChars s; "<![CDATA[" ^ go (0, 0, []) ^ "]]>"
    end

  (* ---- attribute rendering ---- *)

  fun strAttr (name, v) = " " ^ name ^ "=\"" ^ escapeAttr v ^ "\""

  (* The ASCII part of XML's Name production. *)
  fun isName s =
    let fun isStart c = Char.isAlpha c orelse c = #"_" orelse c = #":"
        fun isRest c = isStart c orelse Char.isDigit c orelse c = #"-" orelse c = #"."
    in s <> "" andalso isStart (String.sub (s, 0)) andalso CharVector.all isRest s end

  (* The free-form attributes of an element that already has those in [taken]. *)
  fun attrList taken attrs =
    let
      fun check ((name, _), seen) =
        if not (isName name) then
          raise Invalid ("bad attribute name: " ^ String.toString name)
        else if List.exists (fn n => n = name) seen then
          raise Invalid ("repeated attribute: " ^ name)
        else name :: seen
      val _ = List.foldl check taken attrs
    in String.concat (List.map strAttr attrs) end

  (* ---- the writer ---- *)

  fun isCharData (Chars _) = true
    | isCharData (CData _) = true
    | isCharData _ = false

  (* Elements whose content is text: white space between their children would
     be drawn. *)
  fun isTextTag tag = tag = "text" orelse tag = "tspan" orelse tag = "textPath"

  fun spaces n = CharVector.tabulate (n, fn _ => #" ")

  (* [write (out, indent, num)] gives a function writing one element at a
     nesting depth; [num] formats the geometry of the typed constructors. *)
  fun write (out : string -> unit, indent : int option, num : real -> string) =
    let
      fun numAttr (name, v) = " " ^ name ^ "=\"" ^ num v ^ "\""
      (* the line break and indentation that start a line at [depth] *)
      fun newline depth =
        case indent of
            NONE => ""
          | SOME n => "\n" ^ spaces (n * depth)
      (* [lead] is written in front of the element's first piece, once that
         piece is known to be valid. *)
      fun go inline depth lead el =
        case el of
            Rect { x, y, width, height, attrs } =>
              out (lead ^ "<rect" ^ numAttr ("x", x) ^ numAttr ("y", y)
                   ^ numAttr ("width", width) ^ numAttr ("height", height)
                   ^ attrList ["x", "y", "width", "height"] attrs ^ "/>")
          | Circle { cx, cy, r, attrs } =>
              out (lead ^ "<circle" ^ numAttr ("cx", cx) ^ numAttr ("cy", cy)
                   ^ numAttr ("r", r) ^ attrList ["cx", "cy", "r"] attrs ^ "/>")
          | Line { x1, y1, x2, y2, attrs } =>
              out (lead ^ "<line" ^ numAttr ("x1", x1) ^ numAttr ("y1", y1)
                   ^ numAttr ("x2", x2) ^ numAttr ("y2", y2)
                   ^ attrList ["x1", "y1", "x2", "y2"] attrs ^ "/>")
          | Path d => out (lead ^ "<path d=\"" ^ escapeAttr d ^ "\"/>")
          | Text { x, y, text, attrs } =>
              out (lead ^ "<text" ^ numAttr ("x", x) ^ numAttr ("y", y)
                   ^ attrList ["x", "y"] attrs ^ ">" ^ escapeText text ^ "</text>")
          | Group [] => out (lead ^ "<g></g>")
          | Group els => container inline depth (lead ^ "<g>", "</g>", els)
          | Node { tag, attrs, children } =>
              let
                val () =
                  if isName tag then ()
                  else raise Invalid ("bad tag name: " ^ String.toString tag)
                val start = lead ^ "<" ^ tag ^ attrList [] attrs
              in
                case children of
                    [] => out (start ^ "/>")
                  | _ =>
                      container
                        (inline orelse isTextTag tag
                         orelse List.exists isCharData children)
                        depth (start ^ ">", "</" ^ tag ^ ">", children)
              end
          | Chars s => out (lead ^ escapeText s)
          | CData s => out (lead ^ cdata s)
          | Comment s => out (lead ^ comment s)
          | Raw s => out (lead ^ s)
      and container inline depth (start, stop, els) =
        if inline then (out start; List.app (go true depth "") els; out stop)
        else
          ( out start
          ; List.app (go false (depth + 1) (newline (depth + 1))) els
          ; out (newline depth ^ stop) )
    in
      fn depth => go false depth (newline depth)
    end

  (* A bound keeps the indentation string within what either compiler can
     allocate, so that an absurd indent is [Invalid] and not `Size`. *)
  val maxIndent = 1024

  (* The whole document around an already rendered opening <svg ...> tag. *)
  fun document (out, indent, num, xmlDecl, header) els =
    let
      val () =
        case indent of
            SOME n =>
              if n < 0 then raise Invalid "negative indent"
              else if n > maxIndent then
                raise Invalid ("indent is more than " ^ Int.toString maxIndent)
              else ()
          | NONE => ()
      val lineEnd = case indent of NONE => "" | SOME _ => "\n"
    in
      if xmlDecl then
        out ("<?xml version=\"1.0\" encoding=\"UTF-8\"?>" ^ lineEnd)
      else ();
      out header;
      List.app (write (out, indent, num) 1) els;
      out (lineEnd ^ "</svg>")
    end

  (* Run [f] with an output function that collects into one string. *)
  fun collect f =
    let val acc = ref []
    in f (fn s => acc := s :: !acc); String.concat (List.rev (!acc)) end

  val xmlns = "http://www.w3.org/2000/svg"

  fun toString { width, height, els } =
    if width < 0 orelse height < 0 then raise Invalid "negative document size"
    else
    let
      val w = Int.toString width
      val h = Int.toString height
      val header =
        "<svg xmlns=\"" ^ xmlns ^ "\" width=\"" ^ w
        ^ "\" height=\"" ^ h ^ "\" viewBox=\"0 0 " ^ w ^ " " ^ h ^ "\">"
    in
      collect (fn out => document (out, SOME 2, fmtReal, false, header) els)
    end

  (* ---- document options ---- *)

  datatype length =
      User of real | Px of real | Pt of real | Pc of real | Mm of real
    | Cm of real | In of real | Em of real | Ex of real | Percent of real

  fun lengthParts l =
    case l of
        User r => (r, "") | Px r => (r, "px") | Pt r => (r, "pt")
      | Pc r => (r, "pc") | Mm r => (r, "mm") | Cm r => (r, "cm")
      | In r => (r, "in") | Em r => (r, "em") | Ex r => (r, "ex")
      | Percent r => (r, "%")

  fun lengthPrec prec l =
    let val (r, unit) = lengthParts l in fmtNum prec r ^ unit end

  fun lengthToString l = lengthPrec 6 l

  type options =
    { width : length, height : length
    , viewBox : (real * real * real * real) option
    , preserveAspectRatio : string option
    , xmlDecl : bool
    , indent : int option
    , precision : int
    , rootAttrs : attr list }

  fun defaults (w, h) : options =
    { width = User (Real.fromInt w), height = User (Real.fromInt h)
    , viewBox = SOME (0.0, 0.0, Real.fromInt w, Real.fromInt h)
    , preserveAspectRatio = NONE
    , xmlDecl = false
    , indent = SOME 2
    , precision = 6
    , rootAttrs = [] }

  fun headerOf ({ width, height, viewBox, preserveAspectRatio, precision
                , rootAttrs, ... } : options) =
    let
      fun size l =
        if #1 (lengthParts l) < 0.0 then raise Invalid "negative document size"
        else lengthPrec precision l
      val box =
        case viewBox of
            NONE => []
          | SOME (x, y, w, h) =>
              if w < 0.0 orelse h < 0.0 then raise Invalid "negative viewBox size"
              else [("viewBox", String.concatWith " "
                                  (List.map (fmtNum precision) [x, y, w, h]))]
      val aspect =
        case preserveAspectRatio of
            NONE => []
          | SOME s => [("preserveAspectRatio", s)]
    in
      "<svg"
      ^ attrList []
          ([("xmlns", xmlns), ("width", size width), ("height", size height)]
           @ box @ aspect @ rootAttrs)
      ^ ">"
    end

  fun output out (opts : options) els =
    let
      val num = fmtRealPrec (#precision opts)
      val _ = num 0.0   (* reject a bad precision before writing anything *)
    in
      document (out, #indent opts, num, #xmlDecl opts, headerOf opts) els
    end

  fun toStringWith opts els = collect (fn out => output out opts els)

  (* ---- elements built on Node ---- *)

  fun realAttr (name, v) : attr = (name, fmtReal v)

  fun node tag attrs children =
    Node { tag = tag, attrs = attrs, children = children }

  fun path { d, attrs } = node "path" (("d", d) :: attrs) []
  fun group attrs children = node "g" attrs children

  fun ellipse { cx, cy, rx, ry, attrs } =
    node "ellipse"
      (realAttr ("cx", cx) :: realAttr ("cy", cy) :: realAttr ("rx", rx)
       :: realAttr ("ry", ry) :: attrs) []

  fun pointList pts =
    String.concatWith " "
      (List.map (fn (x, y) => fmtReal x ^ "," ^ fmtReal y) pts)

  fun polyline { points, attrs } =
    node "polyline" (("points", pointList points) :: attrs) []
  fun polygon { points, attrs } =
    node "polygon" (("points", pointList points) :: attrs) []

  fun image { x, y, width, height, href, attrs } =
    node "image"
      (realAttr ("x", x) :: realAttr ("y", y) :: realAttr ("width", width)
       :: realAttr ("height", height) :: ("href", href) :: attrs) []

  fun use { href, x, y, attrs } =
    node "use" (("href", href) :: realAttr ("x", x) :: realAttr ("y", y) :: attrs) []

  fun link { href, attrs } children = node "a" (("href", href) :: attrs) children

  fun defs children = node "defs" [] children
  val symbol = node "symbol"
  val clipPath = node "clipPath"
  val mask = node "mask"
  val marker = node "marker"
  val pattern = node "pattern"

  fun title s = node "title" [] [Chars s]
  fun desc s = node "desc" [] [Chars s]
  fun style css = node "style" [] [CData css]

  (* ---- text ---- *)

  datatype span =
      Plain of string
    | Span of { attrs : attr list, dx : real option, dy : real option
              , spans : span list }
    | TextPath of { href : string, attrs : attr list, spans : span list }

  fun optAttr _ NONE = []
    | optAttr name (SOME v) = [realAttr (name, v)]

  fun spanEl span =
    case span of
        Plain s => Chars s
      | Span { attrs, dx, dy, spans } =>
          node "tspan" (optAttr "dx" dx @ optAttr "dy" dy @ attrs)
            (List.map spanEl spans)
      | TextPath { href, attrs, spans } =>
          node "textPath" (("href", href) :: attrs) (List.map spanEl spans)

  fun text { x, y, attrs } spans =
    node "text" (realAttr ("x", x) :: realAttr ("y", y) :: attrs)
      (List.map spanEl spans)

  (* A `dy` on a tspan without characters moves nothing, so an empty line gets
     no tspan: its line height is added to the `dy` of the next line that has
     text. [skip] counts the line heights since the last tspan written. *)
  fun textLines { x, y, lineHeight, attrs } lines =
    let
      fun line ("", (skip, acc)) = (skip + 1, acc)
        | line (s, (skip, acc)) =
            ( 1
            , node "tspan"
                [ realAttr ("x", x)
                , realAttr ("dy", if skip = 0 then 0.0
                                  else Real.fromInt skip * lineHeight) ]
                [Chars s] :: acc )
    in
      node "text" (realAttr ("x", x) :: realAttr ("y", y) :: attrs)
        (List.rev (#2 (List.foldl line (0, []) lines)))
    end

  fun textPath { href, attrs } spans =
    TextPath { href = href, attrs = attrs, spans = spans }

  (* ---- presentation attributes ---- *)

  datatype paint =
      NoPaint | CurrentColor | Rgb of int * int * int | Named of string
    | Url of string

  fun hex2 n =
    if n < 0 orelse n > 255 then raise Invalid "colour part is not 0 to 255"
    else
      String.map Char.toLower
        (StringCvt.padLeft #"0" 2 (Int.fmt StringCvt.HEX n))

  fun paintToString p =
    case p of
        NoPaint => "none"
      | CurrentColor => "currentColor"
      | Rgb (r, g, b) => "#" ^ hex2 r ^ hex2 g ^ hex2 b
      | Named s => s
      | Url i => "url(#" ^ i ^ ")"

  fun fill p : attr = ("fill", paintToString p)
  fun stroke p : attr = ("stroke", paintToString p)

  (* [v >= 0.0] is false for a NaN, so that is rejected here too. *)
  fun nonNegative name v : attr =
    if v >= 0.0 then (name, fmtReal v)
    else raise Invalid (name ^ " is negative")

  fun unit name v : attr =
    if v >= 0.0 andalso v <= 1.0 then (name, fmtReal v)
    else raise Invalid (name ^ " is not between 0 and 1")

  val strokeWidth = nonNegative "stroke-width"
  val opacity = unit "opacity"
  val fillOpacity = unit "fill-opacity"
  val strokeOpacity = unit "stroke-opacity"

  datatype linecap  = ButtCap | RoundCap | SquareCap
  datatype linejoin = MiterJoin | RoundJoin | BevelJoin
  datatype fillRule = NonZero | EvenOdd
  datatype anchor   = AnchorStart | AnchorMiddle | AnchorEnd

  fun strokeLinecap c : attr =
    ( "stroke-linecap"
    , case c of ButtCap => "butt" | RoundCap => "round" | SquareCap => "square" )

  fun strokeLinejoin j : attr =
    ( "stroke-linejoin"
    , case j of MiterJoin => "miter" | RoundJoin => "round" | BevelJoin => "bevel" )

  fun fillRule r : attr =
    ("fill-rule", case r of NonZero => "nonzero" | EvenOdd => "evenodd")

  fun textAnchor a : attr =
    ( "text-anchor"
    , case a of AnchorStart => "start" | AnchorMiddle => "middle"
              | AnchorEnd => "end" )

  fun strokeDasharray [] : attr = ("stroke-dasharray", "none")
    | strokeDasharray ds =
        ( "stroke-dasharray"
        , String.concatWith ","
            (List.map (fn d => #2 (nonNegative "stroke-dasharray" d)) ds) )

  val fontSize = nonNegative "font-size"
  fun fontFamily s : attr = ("font-family", s)

  fun transform ts : attr = ("transform", Transform.toString ts)

  fun id s : attr = ("id", s)
  fun class s : attr = ("class", s)

  (* ---- gradients (SVG 1.1 section 13.2) ---- *)

  type stop = { offset : real, color : paint, opacity : real }

  fun stopEl ({ offset, color, opacity } : stop) =
    node "stop"
      [ unit "offset" offset, ("stop-color", paintToString color)
      , unit "stop-opacity" opacity ] []

  fun linearGradient { id = i, x1, y1, x2, y2, stops, attrs } =
    node "linearGradient"
      (id i :: realAttr ("x1", x1) :: realAttr ("y1", y1)
       :: realAttr ("x2", x2) :: realAttr ("y2", y2) :: attrs)
      (List.map stopEl stops)

  fun radialGradient { id = i, cx, cy, r, stops, attrs } =
    node "radialGradient"
      (id i :: realAttr ("cx", cx) :: realAttr ("cy", cy)
       :: realAttr ("r", r) :: attrs)
      (List.map stopEl stops)

  datatype units  = UserSpaceOnUse | ObjectBoundingBox
  datatype spread = Pad | Reflect | Repeat

  fun gradientUnits u : attr =
    ( "gradientUnits"
    , case u of UserSpaceOnUse => "userSpaceOnUse"
              | ObjectBoundingBox => "objectBoundingBox" )

  fun spreadMethod s : attr =
    ( "spreadMethod"
    , case s of Pad => "pad" | Reflect => "reflect" | Repeat => "repeat" )

  (* ---- checking references ---- *)

  (* Every `url(#name)` in a string, allowing the quoted forms `url('#name')`
     and `url("#name")`. *)
  fun urlRefs s =
    let
      val n = size s
      fun isEnd c = c = #")" orelse c = #"'" orelse c = #"\""
      fun nameFrom i =
        let fun stop j = if j >= n orelse isEnd (String.sub (s, j)) then j else stop (j + 1)
            val j = stop i
        in (String.substring (s, i, j - i), j) end
      fun go (i, acc) =
        if i + 4 > n then List.rev acc
        else if String.substring (s, i, 4) = "url(" then
          let
            val j = i + 4
            val j = if j < n andalso (String.sub (s, j) = #"'" orelse String.sub (s, j) = #"\"")
                    then j + 1 else j
          in
            if j < n andalso String.sub (s, j) = #"#" then
              let val (name, k) = nameFrom (j + 1) in go (k, name :: acc) end
            else go (j, acc)
          end
        else go (i + 1, acc)
    in
      go (0, [])
    end

  fun attrsOf el =
    case el of
        Rect { attrs, ... } => attrs
      | Circle { attrs, ... } => attrs
      | Line { attrs, ... } => attrs
      | Text { attrs, ... } => attrs
      | Node { attrs, ... } => attrs
      | _ => []

  fun childrenOf (Group els) = els
    | childrenOf (Node { children, ... }) = children
    | childrenOf _ = []

  (* A stable merge sort written with loops, so that a long list does not
     need a deep stack. *)
  fun sortBy (le : 'a * 'a -> bool) (xs : 'a list) : 'a list =
    let
      fun merge ([], ys, acc) = List.revAppend (acc, ys)
        | merge (xs, [], acc) = List.revAppend (acc, xs)
        | merge (x :: xs, y :: ys, acc) =
            if le (x, y) then merge (xs, y :: ys, x :: acc)
            else merge (x :: xs, ys, y :: acc)
      fun pairs (a :: b :: rest, acc) = pairs (rest, merge (a, b, []) :: acc)
        | pairs ([a], acc) = List.rev (a :: acc)
        | pairs ([], acc) = List.rev acc
      fun loop [] = []
        | loop [run] = run
        | loop runs = loop (pairs (runs, []))
    in
      loop (List.map (fn x => [x]) xs)
    end

  (* Sorting the names once keeps this at n log n: each name is paired with
     its position, the pairs are sorted by name to find repeats and look-ups,
     and what is reported is sorted back into document order. *)
  fun check els =
    let
      (* all attributes of the tree, in document order *)
      fun walk (el, acc) = List.foldl walk (List.revAppend (attrsOf el, acc)) (childrenOf el)
      val attrs = List.rev (List.foldl walk [] els)
      fun number xs =
        #2 (List.foldl (fn (x, (i, acc)) => (i + 1, (x : string, i) :: acc)) (0, []) xs)
      fun byName ((a, i : int), (b, j)) =
        case String.compare (a, b) of
            LESS => true
          | GREATER => false
          | EQUAL => i <= j
      fun byPlace ((_, i : int), (_, j)) = i <= j
      (* From pairs sorted by name: the [k]th of each run of one name. *)
      fun pick k sorted =
        let
          fun go ([], _, _, out) = out
            | go ((a, i) :: rest, prev, n, out) =
                let val n = if prev = SOME a then n + 1 else 1
                in go (rest, SOME a, n, if n = k then (a, i) :: out else out) end
        in
          List.map #1 (sortBy byPlace (go (sorted, NONE, 0, [])))
        end
      val ids = List.mapPartial (fn (n, v) => if n = "id" then SOME v else NONE) attrs
      val sortedIds = sortBy byName (number ids)
      (* an id is reported where it is used for the second time *)
      val dups = pick 2 sortedIds
      val idVec = Vector.fromList (List.map #1 sortedIds)
      fun declared r =
        let
          fun search (lo, hi) =
            lo < hi andalso
            let val mid = (lo + hi) div 2
            in
              case String.compare (r, Vector.sub (idVec, mid)) of
                  EQUAL => true
                | LESS => search (lo, mid)
                | GREATER => search (mid + 1, hi)
            end
        in
          search (0, Vector.length idVec)
        end
      fun refsOf (n, v) =
        (if (n = "href" orelse n = "xlink:href") andalso String.isPrefix "#" v
         then [String.extract (v, 1, NONE)] else [])
        @ urlRefs v
      val refs = List.filter (not o declared) (List.concat (List.map refsOf attrs))
      (* a missing name is reported where it is first referred to *)
      val missing = pick 1 (sortBy byName (number refs))
    in
      List.map (fn i => "duplicate id: " ^ i) dups
      @ List.map (fn r => "unresolved reference: #" ^ r) missing
    end

  (* ---- checking strings ---- *)

  fun checkStrings els =
    let
      fun test (what, s, acc) =
        case badByte s of
            NONE => acc
          | SOME (i, why) =>
              (what ^ ": " ^ why ^ " at byte " ^ Int.toString i) :: acc
      fun attrsIn tag (attrs, acc) =
        List.foldl
          (fn ((name, v), acc) =>
             test ("attribute " ^ String.toString name ^ " of " ^ tag, v, acc))
          acc attrs
      fun walk (el, acc) =
        case el of
            Rect { attrs, ... } => attrsIn "rect" (attrs, acc)
          | Circle { attrs, ... } => attrsIn "circle" (attrs, acc)
          | Line { attrs, ... } => attrsIn "line" (attrs, acc)
          | Path d => test ("path data", d, acc)
          | Group els => List.foldl walk acc els
          | Text { text, attrs, ... } =>
              test ("text", text, attrsIn "text" (attrs, acc))
          | Node { tag, attrs, children } =>
              List.foldl walk (attrsIn (String.toString tag) (attrs, acc)) children
          | Chars s => test ("character data", s, acc)
          | CData s => test ("CDATA section", s, acc)
          | Comment s => test ("comment", s, acc)
          | Raw s => test ("raw content", s, acc)
    in
      List.rev (List.foldl walk [] els)
    end

end

structure SvgTransform : SVG_TRANSFORM = Svg.Transform
structure SvgPath : SVG_PATH = Svg.PathData
