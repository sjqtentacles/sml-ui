(* layout.sig

   A pure flexbox-style box-layout solver: a function from a box tree to the
   resolved, absolute rectangle of every box. (Earlier versions of this comment
   said "constraint"; no constraint system is solved, the layout is one
   top-down pass.)

   It is the geometry layer of the pure-SML GUI stack (`sml-ui`), so it is
   kept dependency-free.

   Model. A `box` lays its `children` out along its main axis (`dir`): `Row`
   places them left-to-right, `Column` top-to-bottom. Each box carries:

     - `grow`   : its flex-grow weight, used by its PARENT to share out leftover
                  main-axis space among siblings (CSS `flex-grow`);
     - `basis`  : its preferred main-axis size before growing (CSS `flex-basis`);
                  `NONE` falls back to the box's `min` size on the main axis;
     - `padding`: inner inset - children are laid out inside it;
     - `margin` : outer space reserved around the box within its allocation;
     - `gap`    : space inserted between consecutive children on the main axis;
     - `min`    : minimum width/height (resolved rects never shrink below it);
     - `justify`: distribution of leftover main-axis space (only when no child
                  grows): `JStart`/`JCenter`/`JEnd`/`SpaceBetween`/`SpaceAround`;
     - `align`  : cross-axis placement of children: `Start`/`Center`/`End`, or
                  `Stretch` to fill the cross axis;
     - `tag`    : an opaque caller value, echoed back with the resolved rect so
                  callers can map geometry to their own widgets.

   `solve` places the root's margin box at the viewport, then returns every box
   paired with its absolute resolved rect in PRE-ORDER (parent before children).
   All reals are formatted for output via `fmtReal` (decimal point always,
   leading "-" never "~") so geometry is byte-identical across MLton and Poly/ML.

   Limits of `solve`. The root always fills the viewport (less its margin), so
   the root's own `grow` and `basis` are ignored. Children that overflow their
   parent are NOT shrunk: they keep their base sizes and run past the end.
   `solve` measures nothing bottom-up: a container with `basis = NONE` and a
   zero `min` gets main size 0 unless it grows. Use `fit` (below) to give every
   box a `min` equal to the size of its content first, or use `structure Flex`
   (flex.sig), which sizes to content, shrinks, wraps and honours maxima.

   Everything after `fmtReal` in the signature was added later and leaves
   `solve` and `fmtReal` exactly as they were. *)

signature LAYOUT =
sig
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

  (* Solve within a fixed viewport; returns each box's tag paired with its
     absolute resolved rect, in pre-order (root first). *)
  val solve : { width : real, height : real } -> 'a box -> ('a option * rect) list

  (* Deterministic real formatting: always a decimal point, leading "-" for
     negatives (never SML's "~"). E.g. 10.0 -> "10.0", ~2.5 -> "-2.5". *)
  val fmtReal : real -> string

  (* ---- builders ----------------------------------------------------------

     `box` is the default box: `Row`, `JStart`, `Stretch`, grow 0, no basis,
     zero padding/margin/gap/min, no tag, no children. The `with...` functions
     return a copy with one field replaced, so a box can be written as

       withGrow 1.0 (withTag "main" (column [a, b]))

     without spelling out all eleven fields. *)
  val noEdges : edges
  val uniform : real -> edges                 (* the same inset on all sides *)
  val symmetric : { horizontal : real, vertical : real } -> edges

  val box    : 'a box
  val row    : 'a box list -> 'a box          (* `box` with dir = Row    *)
  val column : 'a box list -> 'a box          (* `box` with dir = Column *)
  (* a childless box with the given tag and `min` size *)
  val leaf   : 'a * size -> 'a box

  val withTag      : 'a -> 'a box -> 'a box
  val withoutTag   : 'a box -> 'a box
  val withDir      : dir -> 'a box -> 'a box
  val withJustify  : justify -> 'a box -> 'a box
  val withAlign    : align -> 'a box -> 'a box
  val withGrow     : real -> 'a box -> 'a box
  val withBasis    : real option -> 'a box -> 'a box
  val withPadding  : edges -> 'a box -> 'a box
  val withMargin   : edges -> 'a box -> 'a box
  val withGap      : real -> 'a box -> 'a box
  val withMin      : size -> 'a box -> 'a box
  val withChildren : 'a box list -> 'a box -> 'a box

  (* ---- intrinsic size ------------------------------------------------------

     `measure b` is the border-box size `b` needs for its content, computed
     bottom-up in one pass:
       main axis : padding + sum over children of (base size + margins) + gaps
       cross axis: padding + the largest (child cross size + margins)
     and never below `min` on either axis. A child's base size is its measured
     main size, or its `basis` when that is larger. A childless box measures as
     its `min`. `grow` plays no part. O(number of boxes).

     `fit b` returns `b` with every box's `min` raised to its measured size
     (nothing else changes). `solve vp (fit b)` therefore lays out content-sized
     containers: a `Column` holding a `Row` toolbar with no basis no longer
     gives the toolbar height 0. Note that `min` is also a floor, so after
     `fit` a box is never allotted less than its content needs, even if its
     `basis` is smaller. `fit (fit b)` measures the same as `fit b`. *)
  val measure : 'a box -> size
  val fit     : 'a box -> 'a box

  (* ---- result tree ---------------------------------------------------------

     `solveTree` computes the same rectangles as `solve` (bit for bit) but
     returns them as a tree mirroring the box tree, each node also carrying its
     content rect (border rect less padding, never negative in size).
     `flatten (solveTree vp b) = solve vp b`. Unlike `solve`, whose list
     building costs O(boxes x depth), `solveTree` and `flatten` are linear. *)
  datatype 'a laid = Laid of
    { tag : 'a option, rect : rect, content : rect, children : 'a laid list }

  val solveTree : { width : real, height : real } -> 'a box -> 'a laid

  (* pre-order list of (tag, border rect): root first *)
  val flatten : 'a laid -> ('a option * rect) list
  (* number of nodes *)
  val count : 'a laid -> int

  (* `hitTest t (px, py)`: tags of the boxes under the point, innermost first.
     A box contains the point when x <= px < x + w and y <= py < y + h. The
     search descends only through boxes that contain the point, and where
     siblings overlap the later sibling (drawn on top) wins. Untagged boxes are
     passed through but contribute no tag. [] when the root misses. *)
  val hitTest : 'a laid -> real * real -> 'a list

  (* first node, in pre-order, whose tag satisfies the predicate *)
  val findTag : ('a -> bool) -> 'a laid -> rect option

  (* bounding rectangle of the node and every descendant (the scrollable
     extent when children overflow) *)
  val overflow : 'a laid -> rect

  (* Round to whole units for pixel output. Each EDGE (x, y, x + w, y + h) is
     rounded half up, and sizes are the differences of rounded edges, so boxes
     that shared an edge still share it: no gaps, no overlaps. *)
  val snap : 'a laid -> 'a laid

  (* "(x,y,w,h)" using fmtReal *)
  val rectToString : rect -> string
end
