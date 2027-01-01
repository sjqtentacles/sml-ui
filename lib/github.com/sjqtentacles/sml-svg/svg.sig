(* svg.sig

   A small, pure SVG document builder and serializer. You describe a drawing as
   a tree of `el` values, then `toString` renders a complete, pretty-printed
   `<svg>` document. Rendering is deterministic and byte-identical under both
   MLton and Poly/ML:

     - one element per line, children of a group indented two columns;
     - every coordinate is a `real` formatted by `fmtReal`, which always emits a
       decimal point and uses a leading "-" (never SML's "~") so the same bytes
       come out of either compiler;
     - attribute values and text content are XML-escaped.

   Shapes (`Rect`/`Circle`/`Line`/`Text`) carry a free-form `attrs` list of
   `(name, value)` pairs rendered verbatim (escaped) after the geometry, so
   styling such as `("fill", "red")` or `("stroke-width", "2")` needs no
   dedicated constructor. `Path` is raw path data; `Group` wraps a `<g>`.
   `Node` writes any other element, and the functions below (`ellipse`,
   `polygon`, `linearGradient`, `text`, ...) build the common ones from it.

   This file holds three signatures: `SVG_TRANSFORM` (the `transform`
   attribute and 2-D affine matrices), `SVG_PATH` (a typed builder for path
   data) and `SVG` itself. The structures are `Svg`, and `SvgTransform` and
   `SvgPath`, which are `Svg.Transform` and `Svg.PathData` under shorter
   names. *)

(* ---- transforms ---- *)

signature SVG_TRANSFORM =
sig
  (* The affine matrix (a, b, c, d, e, f) of SVG 1.1 section 7.4: it maps
     (x, y) to (a*x + c*y + e, b*x + d*y + f). *)
  type matrix = real * real * real * real * real * real

  (* One item of a `transform` attribute (SVG 1.1 section 7.6). Angles are in
     degrees. `RotateAbout (angle, cx, cy)` rotates about the point (cx, cy),
     in the argument order of SVG's `rotate(angle cx cy)`. *)
  datatype t =
      Translate of real * real
    | Scale of real * real
    | Rotate of real
    | RotateAbout of real * real * real
    | SkewX of real
    | SkewY of real
    | Matrix of matrix

  (* The value of a `transform` attribute, e.g.
     `[Translate (10.0, 20.0), Rotate 45.0]` gives
     `translate(10.0,20.0) rotate(45.0)`. Numbers go through `Svg.fmtReal`, so
     an infinity or NaN raises `Svg.Invalid`. The empty list gives "". *)
  val toString : t list -> string

  val identity : matrix

  (* The matrix of a transform list. As in SVG the list is applied right to
     left: the last item acts on the point first. Rotations by a multiple of
     90 degrees are exact. A `SkewX` or `SkewY` by an odd multiple of 90
     degrees (90, 270, -90, ...) has no matrix, its tangent being undefined,
     and raises `Svg.Invalid`; `toString` above still writes such an item as
     given. *)
  val toMatrix : t list -> matrix

  (* `compose (m1, m2)` is the matrix product m1 * m2: apply m2, then m1. So
     `toMatrix (ts @ us) = compose (toMatrix ts, toMatrix us)`. *)
  val compose : matrix * matrix -> matrix

  (* The inverse, or NONE when the determinant a*d - b*c, as computed in
     floating point, is zero or not finite. That includes matrices whose
     entries are so small or so large that the product underflows to zero or
     overflows, such as (1E~200, 0, 0, 1E~200, 0, 0). *)
  val invert : matrix -> matrix option

  val applyMatrix : matrix -> real * real -> real * real

  (* `apply ts p = applyMatrix (toMatrix ts) p`, so it raises `Svg.Invalid`
     where `toMatrix` does. *)
  val apply : t list -> real * real -> real * real
end

(* ---- path data ---- *)

signature SVG_PATH =
sig
  type pt = real * real

  (* The path commands of SVG 1.1 section 8.3. `ArcTo` takes the rotation of
     the ellipse's x axis in degrees. *)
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

  (* A command with absolute (`rel = false`, upper-case letter) or relative
     (`rel = true`, lower-case letter) coordinates. *)
  type seg = { rel : bool, cmd : cmd }

  val abs : cmd -> seg
  val rel : cmd -> seg

  (* The `d` attribute: one command letter per segment followed by its numbers,
     everything separated by single spaces, e.g. `M0.0 0.0 L10.0 5.0 Z`.
     Numbers go through `Svg.fmtReal` (`toStringPrec` takes the number of
     fractional digits instead of 6); an infinity or NaN raises `Svg.Invalid`.
     The empty list gives "".

     Also raises `Svg.Invalid` for data the path grammar of SVG 1.1 section
     8.3.9 has no place for: a list whose first segment is not a `MoveTo`
     (absolute or relative), and an `ArcTo` with a negative `rx` or `ry`. So
     the helpers below raise it through `toString` when given a negative
     radius (`circle`, `ellipse`); `arc` raises it itself. *)
  val toString : seg list -> string
  val toStringPrec : int -> seg list -> string

  (* Closed outlines, all in absolute coordinates, drawn in the direction the
     SVG basic shapes use. `roundedRect` clamps `rx` to half the width and `ry`
     to half the height, as `<rect>` does, and is `rect` when either is 0.
     `circle` and `ellipse` are two half arcs. *)
  val rect : { x : real, y : real, width : real, height : real } -> seg list
  val roundedRect : { x : real, y : real, width : real, height : real
                    , rx : real, ry : real } -> seg list
  val circle : { cx : real, cy : real, r : real } -> seg list
  val ellipse : { cx : real, cy : real, rx : real, ry : real } -> seg list

  (* `MoveTo` the first point and `LineTo` the rest; `polygon` adds `Close`.
     No points give no segments. *)
  val polyline : pt list -> seg list
  val polygon : pt list -> seg list

  (* A circular arc from angle `startDeg` to `endDeg`, measured from the
     positive x axis towards the positive y axis (clockwise on screen): a
     `MoveTo` the start point and one `ArcTo` for up to three quarters of a
     turn (270 degrees). A longer arc is two `ArcTo`s of half the angle each,
     because a single one that all but closes would end on the digits it
     started from, and a viewer draws nothing for that; 360 degrees or more
     draws the whole circle. `endDeg < startDeg` runs the other way. Equal
     angles give only the `MoveTo`. Raises `Svg.Invalid` for a negative
     `r`. *)
  val arc : { cx : real, cy : real, r : real, startDeg : real, endDeg : real }
            -> seg list
end

(* ---- documents ---- *)

signature SVG =
sig
  (* Raised, with the reason, for input that has no valid SVG rendering. *)
  exception Invalid of string

  (* An XML attribute as a (name, value) pair. The value is escaped on render. *)
  type attr = string * string

  (* `Node` is any element: `<tag attrs/>` without children, otherwise an
     opening tag, the children and a closing tag. `Chars` is escaped character
     data, `CData` a CDATA section (a `]]>` in it is split over two sections),
     `Comment` a comment, and `Raw` is written exactly as given, unchecked.

     A carriage return in a `Comment` is written as it is, since a comment
     has no way to escape one; an XML reader hands it back as a line feed
     (and CR LF as one line feed). Everywhere else a carriage return
     survives reading.

     Layout: children normally go one per line, indented. A `Node` named
     `text`, `tspan` or `textPath`, or one with a `Chars` or `CData` child,
     is written on one line with nothing inserted between its descendants,
     because white space is significant there. A `Group` is always laid out
     one child per line, even around `Chars`. *)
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

  (* Render a complete `<svg>` document (with xmlns/width/height/viewBox) for a
     canvas of the given pixel size and element list. The result is
     pretty-printed and has no trailing newline. Raises [Invalid] on a negative
     size, a non-finite coordinate, a control character that XML 1.0 forbids
     (in text, path data, a comment or an attribute value), an attribute or
     tag name that is not ASCII letters, digits and `_ - . :` starting with a
     letter, `_` or `:`, a name given twice on one element, geometry included,
     or a comment that contains `--` or ends in `-`.

     Precondition: every string in the tree (text, path data, attribute
     values, comments, CDATA, `Raw`) is valid UTF-8 and holds neither U+FFFE
     nor U+FFFF. This is NOT checked here: the bytes are written as given,
     and a document built from other bytes is not well-formed XML. Test with
     `checkStrings` (or `validString`) first when the strings come from
     outside. *)
  val toString : { width : int, height : int, els : el list } -> string

  (* Deterministic real formatting: fixed-precision, trailing zeros trimmed but
     always keeping a decimal point, with a leading "-" for negatives. E.g.
     `10.0 -> "10.0"`, `3.14 -> "3.14"`, `~2.5 -> "-2.5"`, `0.0 -> "0.0"`.
     Six fractional digits are kept, so a magnitude below 0.0000005 prints as
     "0.0"; large magnitudes are written out in full, never with an exponent.
     Raises [Invalid] on an infinity or NaN. *)
  val fmtReal : real -> string

  (* `fmtReal` with the given number of fractional digits (0 to 20) instead
     of 6: `fmtRealPrec 2 3.14159 = "3.14"`, `fmtRealPrec 0 2.7 = "3.0"`.
     Raises [Invalid] outside that range. `fmtReal = fmtRealPrec 6`. *)
  val fmtRealPrec : int -> real -> string

  (* The escaping `toString` applies to character data and to attribute
     values: `& < >` become entities, as does `"` in an attribute value; a
     carriage return, and in an attribute value a tab or newline, becomes a
     character reference. Raises [Invalid] on any other control character.
     Bytes above 127 pass through untouched, so the result is valid UTF-8
     only if the argument is (see `validString`). *)
  val escapeText : string -> string
  val escapeAttr : string -> string

  (* ---- document options ---- *)

  (* A length with its unit; `User` is a bare number (user units, which are
     pixels at the top level). Whole numbers print without a fraction:
     `Mm 210.0` is `210mm`, `Percent 12.5` is `12.5%`. *)
  datatype length =
      User of real | Px of real | Pt of real | Pc of real | Mm of real
    | Cm of real | In of real | Em of real | Ex of real | Percent of real

  val lengthToString : length -> string

  (* `viewBox` is (min-x, min-y, width, height), left out when NONE.
     `xmlDecl` writes `<?xml version="1.0" encoding="UTF-8"?>` first.
     `indent` is the number of columns per nesting level; NONE writes the
     whole document on one line. `precision` is the number of fractional
     digits for the numbers the serializer formats itself (the header and the
     geometry of `Rect`/`Circle`/`Line`/`Text`); the helper functions below
     format their numbers with `fmtReal` when they are called. `rootAttrs`
     are further attributes of the `<svg>` element, for instance
     `("xmlns:xlink", "http://www.w3.org/1999/xlink")`. *)
  type options =
    { width : length, height : length
    , viewBox : (real * real * real * real) option
    , preserveAspectRatio : string option
    , xmlDecl : bool
    , indent : int option
    , precision : int
    , rootAttrs : attr list }

  (* The options `toString` uses for a canvas of that pixel size:
     `toString { width = w, height = h, els = els }` is
     `toStringWith (defaults (w, h)) els`, for sizes up to 2^53
     (9007199254740992). `defaults` turns the size into reals, so where `int`
     is wider than that (Poly/ML), a larger size that is not a multiple of a
     power of two is rounded here, while `toString` writes every digit. *)
  val defaults : int * int -> options

  (* `toString` with options, and the same precondition on the strings
     (`rootAttrs` and `preserveAspectRatio` included). Also raises [Invalid]
     for a negative width, height or view-box size, an indent that is
     negative or above 1024, or a precision outside 0 to 20. Header numbers
     are rounded to `precision` digits like all others, ties to even: at
     precision 0 a width of `Px 0.4` is `0px` and 2.5 is `2`. *)
  val toStringWith : options -> el list -> string

  (* `output write opts els` passes the document to `write` piece by piece
     instead of building one string; the pieces concatenated are exactly
     `toStringWith opts els`. If [Invalid] is raised, the pieces before the
     offending element have already been written. *)
  val output : (string -> unit) -> options -> el list -> unit

  (* ---- elements built on Node ---- *)

  (* `realAttr (name, v) = (name, fmtReal v)`. *)
  val realAttr : string * real -> attr

  (* `Path` and `Group` with attributes: `path { d, attrs }` is
     `<path d="..." .../>` and `group attrs children` a `<g ...>`. *)
  val path  : { d : string, attrs : attr list } -> el
  val group : attr list -> el list -> el

  val ellipse  : { cx : real, cy : real, rx : real, ry : real
                 , attrs : attr list } -> el
  (* `points` is written as `x,y x,y ...`. *)
  val polyline : { points : (real * real) list, attrs : attr list } -> el
  val polygon  : { points : (real * real) list, attrs : attr list } -> el

  (* References use the plain `href` attribute of SVG 2. For a reader that
     only knows SVG 1.1, build the element with `Node` and `xlink:href`, and
     declare the namespace in `rootAttrs`. *)
  val image : { x : real, y : real, width : real, height : real
              , href : string, attrs : attr list } -> el
  val use   : { href : string, x : real, y : real, attrs : attr list } -> el
  val link  : { href : string, attrs : attr list } -> el list -> el

  val defs     : el list -> el
  val symbol   : attr list -> el list -> el
  val clipPath : attr list -> el list -> el
  val mask     : attr list -> el list -> el
  val marker   : attr list -> el list -> el
  val pattern  : attr list -> el list -> el

  val title : string -> el
  val desc  : string -> el
  (* A `<style>` element holding the CSS in a CDATA section. *)
  val style : string -> el

  (* ---- text ---- *)

  (* Text content: plain characters, a `<tspan>` (with optional `dx`/`dy`
     offsets) or a `<textPath>` following the path named by `href`. *)
  datatype span =
      Plain of string
    | Span of { attrs : attr list, dx : real option, dy : real option
              , spans : span list }
    | TextPath of { href : string, attrs : attr list, spans : span list }

  (* A `<text>` element written on one line, with no white space added. *)
  val text : { x : real, y : real, attrs : attr list } -> span list -> el

  (* One `<tspan>` per line, each with `x` and a `dy` of `lineHeight` (0 for
     the first), so line i starts at `y + i * lineHeight`. An empty string
     is a blank line: it gets no `<tspan>` (a `dy` on one without characters
     would move nothing) and the next line with text carries the `dy` for
     both, e.g. `["a", "", "b"]` gives `dy="0.0"` and `dy` twice
     `lineHeight`. Blank lines at the end write nothing. *)
  val textLines : { x : real, y : real, lineHeight : real, attrs : attr list }
                  -> string list -> el

  val textPath : { href : string, attrs : attr list } -> span list -> span

  (* ---- presentation attributes ---- *)

  structure Transform : SVG_TRANSFORM
  structure PathData : SVG_PATH

  (* `Rgb (r, g, b)` prints as `#rrggbb` and raises [Invalid] unless each
     part is 0 to 255. `Named` is any other colour syntax, written as given.
     `Url id` is `url(#id)`, a reference to a gradient or pattern. *)
  datatype paint =
      NoPaint | CurrentColor | Rgb of int * int * int | Named of string
    | Url of string

  val paintToString : paint -> string

  val fill   : paint -> attr
  val stroke : paint -> attr

  (* Widths, font sizes and dash lengths raise [Invalid] when negative;
     opacities raise it outside 0 to 1. *)
  val strokeWidth   : real -> attr
  val opacity       : real -> attr
  val fillOpacity   : real -> attr
  val strokeOpacity : real -> attr

  datatype linecap  = ButtCap | RoundCap | SquareCap
  datatype linejoin = MiterJoin | RoundJoin | BevelJoin
  datatype fillRule = NonZero | EvenOdd
  datatype anchor   = AnchorStart | AnchorMiddle | AnchorEnd

  val strokeLinecap  : linecap -> attr
  val strokeLinejoin : linejoin -> attr
  val fillRule       : fillRule -> attr
  val textAnchor     : anchor -> attr

  (* The empty list is `none`. *)
  val strokeDasharray : real list -> attr

  val fontSize   : real -> attr
  val fontFamily : string -> attr

  val transform : Transform.t list -> attr

  val id    : string -> attr
  val class : string -> attr

  (* ---- gradients ---- *)

  (* `offset` and `opacity` are 0 to 1, else [Invalid]. *)
  type stop = { offset : real, color : paint, opacity : real }

  val linearGradient :
    { id : string, x1 : real, y1 : real, x2 : real, y2 : real
    , stops : stop list, attrs : attr list } -> el
  val radialGradient :
    { id : string, cx : real, cy : real, r : real
    , stops : stop list, attrs : attr list } -> el

  datatype units  = UserSpaceOnUse | ObjectBoundingBox
  datatype spread = Pad | Reflect | Repeat

  (* Also right for `patternUnits` and the like: take the value with `#2`. *)
  val gradientUnits : units -> attr
  val spreadMethod  : spread -> attr

  (* ---- checking references ---- *)

  (* Problems `toString` does not catch, in document order: `duplicate id: x`
     for an `id` value used more than once, and `unresolved reference: #x`
     for a `url(#x)` in any attribute value, or an `href`/`xlink:href` of
     `#x`, when no element has that id. Each problem is reported once; the
     empty list means none. `Raw` content is not looked at. The time taken
     grows as n log n in the number of attributes. *)
  val check : el list -> string list

  (* ---- checking strings ---- *)

  (* The precondition of `toString`, `toStringWith` and `output`: true when
     the string is well-formed UTF-8 (RFC 3629: no stray or missing
     continuation bytes, no overlong forms, no surrogates, nothing above
     U+10FFFF) and holds neither U+FFFE nor U+FFFF, which XML 1.0 does not
     allow. ASCII strings are always valid. Control characters are not this
     function's business: `toString` raises [Invalid] for those. *)
  val validString : string -> bool

  (* The strings of a tree that fail `validString`, in document order, one
     line per string, naming the place and the offset of the first bad byte:
     `text: invalid UTF-8 at byte 3`, `attribute fill of rect: U+FFFE at
     byte 0`. The places are `text`, `path data`, `character data`, `CDATA
     section`, `comment`, `raw content` and `attribute NAME of TAG`. The
     empty list means `toString` writes valid UTF-8 for this tree. Root
     attributes are not part of the tree; test them with `validString`. *)
  val checkStrings : el list -> string list
end
