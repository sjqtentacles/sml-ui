(* flex.sig

   A fuller flexbox solver than `Layout.solve`, under its own name so that
   `Layout.solve` keeps its behaviour. It follows the layout algorithm of

     CSS Flexible Box Layout Module Level 1, W3C, section 9
     (https://www.w3.org/TR/css-flexbox-1/#layout-algorithm)

   for the features it has; the flexible-length loop is section 9.7, the
   intrinsic sizes are section 9.9 and the alignment fallbacks section 8.2.
   What it adds over `Layout`:

     - content sizing: a node with no `basis`/`width`/`height` is as large as
       its content (children, or a caller-supplied `measure` function for
       leaves such as text), so containers need no hand-computed sizes;
     - `shrink`: overflow is removed in proportion to shrink x base size
       (the base size inside the padding, 9.7 step 4c);
     - `max` sizes and definite `width`/`height`;
     - the freeze-and-redistribute loop: space a child cannot take (it hit
       `min` or `max`) is shared again among the others;
     - a grow (or shrink) sum below 1 hands out only that fraction;
     - `justify` always applies to whatever space is left, including
       `SpaceEvenly`; with overflow `JCenter` overflows on both sides,
       `JEnd` at the start, and the `Space...` modes keep the start edge in
       view;
     - `RowReverse` / `ColumnReverse`, `order`, `alignSelf`, auto margins;
     - wrapping into lines (`Wrap`, `WrapReverse`) with `alignContent` and a
       separate cross-axis gap.

   Not implemented: baseline alignment, percentages, `aspect-ratio`,
   absolutely positioned children, `visibility: collapse`, and the automatic
   content-based minimum size of CSS (`min-width: auto`): `min` defaults to 0,
   so a child may be shrunk below its content unless you give it a `min` or
   `shrink = 0`.

   Differences from a browser, for trees within those features. Compared with
   Chrome 157 on random trees, trees without nesting agree; nested ones differ
   only in these cases:

     - A `measure` function cannot say how narrow its content can get (its
       longest word), so the min-content width of a measured leaf is taken to
       be 0 inside its padding. A browser keeps a text box that is fitted to
       less room than its longest word as wide as that word. Give the leaf a
       `min` if that matters.
     - In a wrapping column, a child that is neither stretched nor given a
       `width` keeps the width it was measured at (9.4 step 11). Chrome fits
       it again to the width of its line, which can be wider than the column.
     - The min-content width of a wrapping row honours a child's inflexible
       `basis` (9.9.1.3); Chrome ignores it there.
     - A wrapping column sized by its content breaks its lines at that height
       (9.3 step 5). Chrome does not break at all then; only a negative margin
       can make the two differ.
     - Chrome rounds to 1/64 of a unit, which can tip a comparison the other
       way.

   Where the specification leaves the intrinsic width of a row open (9.9.1.2)
   this module does what Chrome does: the sum of the children's widths, where
   a `basis` is an upper bound for a child that cannot grow and a lower bound
   for one that cannot shrink. The height of a column sized by its content is
   the sum of its children's hypothetical heights, `basis` included.

   Sizes are border-box: `width`, `height`, `min`, `max` and every reported
   rect include padding and exclude margin. A box is never smaller than its
   own padding, whatever `width`, `max` or shrinking say. `min` and `max` do
   not change the base size that growing and shrinking start from (9.2 step 3).

   Inputs are sanitised rather than rejected, so no exception is raised for
   any real value: a NaN, infinite or negative `grow`, `shrink`, gap, padding,
   `min` or viewport size counts as 0; a NaN or infinite margin counts as 0
   (negative margins are legal); a NaN or infinite `basis`, `width`, `height`
   or `max` counts as unset, a negative one as 0; and any finite magnitude
   above 1E60 counts as 1E60. Every coordinate returned is therefore finite.
   In sizes returned by a `measure` function a NaN, infinity or negative
   counts as 0. (An exception raised by a `measure` function itself does
   propagate.)

   Rounding. A box sized to its content has that content's width only up to
   the last bit, so lines are broken and text is measured again only when the
   content is too wide by more than one part in 1E9.

   Cost. Linear in the number of nodes, with these exceptions. The
   flexible-length loop of a line repeats once per group of children frozen
   at a `min`/`max` (normally one to three rounds; as many rounds as children
   in a contrived worst case). A subtree that contains a `measure` leaf or a
   wrapping row is measured again each time it is asked for its height at a
   new width; each node remembers its last answer, which is enough to keep
   the usual case (text inside nested containers, solved once) linear. And
   wrapping columns nested in one another take time quadratic in the depth of
   that nesting, because their width and height depend on each other.
   Recursion is as deep as the tree.

   The arithmetic is IEEE double add, subtract, multiply, divide and compare
   only; the test suite checks a digest of the exact bits of 1,500 random
   layouts on both MLton and Poly/ML. *)

signature FLEX =
sig
  datatype dir = Row | Column | RowReverse | ColumnReverse
  datatype wrap = NoWrap | Wrap | WrapReverse
  datatype justify =
    JStart | JCenter | JEnd | SpaceBetween | SpaceAround | SpaceEvenly
  datatype align = datatype Layout.align      (* Start | Center | End | Stretch *)
  datatype alignContent =
    CStart | CCenter | CEnd | CStretch | CSpaceBetween | CSpaceAround

  type edges = Layout.edges
  type size  = Layout.size
  type rect  = Layout.rect
  type sides = { top : bool, right : bool, bottom : bool, left : bool }

  (* A node is abstract: build it from `node` (or `row`, `column`, `sized`,
     `text`) with the `with...` functions, so fields can be added later
     without breaking callers. *)
  type 'a node

  (* Defaults (those of CSS): dir Row, NoWrap, JStart, align Stretch,
     alignContent CStretch, no alignSelf, grow 0, shrink 1, no basis, no
     width/height, min 0, no max, zero padding/margin/gaps, order 0, no auto
     margins, no measure function, no tag, no children. *)
  val node   : 'a node
  val row    : 'a node list -> 'a node
  val column : 'a node list -> 'a node
  (* a leaf with definite width and height *)
  val sized  : real * real -> 'a node
  (* a leaf sized by a function; see `withMeasure` *)
  val text   : (real option -> size) -> 'a node

  val withTag          : 'a -> 'a node -> 'a node
  val withChildren     : 'a node list -> 'a node -> 'a node

  (* container properties *)
  val withDir          : dir -> 'a node -> 'a node
  val withWrap         : wrap -> 'a node -> 'a node
  val withJustify      : justify -> 'a node -> 'a node
  val withAlign        : align -> 'a node -> 'a node          (* align-items *)
  val withAlignContent : alignContent -> 'a node -> 'a node
  val withPadding      : edges -> 'a node -> 'a node
  val withGap          : real -> 'a node -> 'a node           (* both gaps *)
  (* `main` separates children along the main axis, `cross` separates lines *)
  val withGaps         : { main : real, cross : real } -> 'a node -> 'a node

  (* properties a node has as a child *)
  val withGrow         : real -> 'a node -> 'a node
  val withShrink       : real -> 'a node -> 'a node
  val withBasis        : real option -> 'a node -> 'a node
  val withAlignSelf    : align option -> 'a node -> 'a node
  (* children are laid out in increasing `order` (ties keep source order);
     results are still reported in source order *)
  val withOrder        : int -> 'a node -> 'a node
  val withMargin       : edges -> 'a node -> 'a node
  (* Sides marked `true` are auto margins: their value in `withMargin` is
     ignored and they absorb positive free space (main axis: before `justify`,
     shared equally among the line's auto margins; cross axis: instead of
     `align`). *)
  val withMarginAuto   : sides -> 'a node -> 'a node

  (* sizes *)
  val withWidth        : real option -> 'a node -> 'a node
  val withHeight       : real option -> 'a node -> 'a node
  val withMin          : size -> 'a node -> 'a node
  val withMax          : { w : real option, h : real option } -> 'a node -> 'a node

  (* Content size of a childless node, for text and other content measured by
     the caller. The function is given the available content-box width and
     returns the content size (without the node's padding). It is called once
     with NONE for the natural (unwrapped) size, and with SOME w when the node
     ends up narrower than that (by `width`, `max`, shrinking or lack of
     room); only the height of that answer is used, and it should be what the
     content needs once wrapped to w. It is not called again when the node is
     at least as wide as its natural width. It must be a pure function.
     Ignored on a node with children. *)
  val withMeasure      : (real option -> size) -> 'a node -> 'a node

  (* The same tree as a `Layout` box, with `shrink = 0` (`Layout.solve` never
     shrinks), and with a leaf's `min` as its `basis` if it has none (there
     `Layout.solve` starts from `min`, where CSS starts from the content).
     The result follows the rules of this module, which agree with
     `Layout.solve` when every box has a `basis` or is a leaf, nothing
     overflows, and the grow weights of each container sum to 0 or to at
     least 1; they differ where `Layout.solve` gives a content-less container
     size 0, skips `justify`, or clamps overflow. *)
  val fromBox : 'a Layout.box -> 'a node

  (* Natural border-box size: what the node would take with unlimited room
     (its max-content width, and its height at that width). *)
  val measure : 'a node -> size
  (* Border-box size when the given width is on offer: the node's own width,
     or else fit-content, that is the natural width if there is room for it
     and otherwise all the room, but never less than the content can be
     narrowed to. The height is that of the content wrapped to that width. *)
  val measureWithin : real -> 'a node -> size

  (* The root's border box is the viewport less the root's margin, clamped to
     the root's `min`/`max`; the root's `grow`, `shrink`, `basis`, `width` and
     `height` are not used. `solve` returns (tag, border rect) in source
     pre-order, like `Layout.solve`; `solveTree` returns the same rects as a
     tree for `Layout.hitTest`, `Layout.snap` and friends.
     `solve vp n = Layout.flatten (solveTree vp n)`. *)
  val solve     : { width : real, height : real } -> 'a node
                  -> ('a option * rect) list
  val solveTree : { width : real, height : real } -> 'a node -> 'a Layout.laid
end
