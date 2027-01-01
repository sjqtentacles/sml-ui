(* pretty.sig

   A Wadler/Leijen "prettier printer": pure combinators that build an abstract
   `doc`, plus a `pretty` renderer that lays the document out within a maximum
   line width. `group` chooses a flat (single-line) layout when it fits and a
   broken (multi-line) layout otherwise. Rendering is deterministic. *)

signature PRETTY =
sig
  type doc

  (* The empty document; identity for `concat`. *)
  val empty : doc

  (* A document containing literal text (assumed to contain no newlines). *)
  val text : string -> doc

  (* A line break that becomes a single space when flattened (inside a
     `group` that fits). *)
  val line : doc

  (* A line break that becomes nothing when flattened. *)
  val softline : doc

  (* A line break that is always rendered as a newline, even inside a `group`
     that would otherwise fit on one line (it forces the group to break). *)
  val hardline : doc

  (* `nest n d` increases the indentation of line breaks inside `d` by `n`
     columns. Indentation takes effect on the next broken line. *)
  val nest : int -> doc -> doc

  (* `group d` renders `d` flat (all `line`/`softline` collapsed) if the flat
     layout fits in the remaining width; otherwise renders `d` as-is. *)
  val group : doc -> doc

  (* Concatenate two documents. `<>` is the infix form. *)
  val concat : doc * doc -> doc
  val <>  : doc * doc -> doc

  (* Concatenate two documents separated by a space. *)
  val <+> : doc * doc -> doc

  (* Concatenate two documents separated by a `softline`. *)
  val </> : doc * doc -> doc

  (* `vsep ds` joins documents with `line` (vertical when broken). *)
  val vsep : doc list -> doc

  (* `hsep ds` joins documents with a single space. *)
  val hsep : doc list -> doc

  (* `pretty w d` renders `d` as a string, trying to keep lines within `w`
     columns. Each UTF-8 code point in a `text` counts as one column (combining
     marks and double-width characters are not treated specially). *)
  val pretty : int -> doc -> string

  (* ------------------------------------------------------------------
     Everything below was added after the first release. Nothing above
     changed.

     Names and Leijen's wl-pprint (Text.PrettyPrint.Leijen). Two names in
     this library predate the comparison and mean something else there:

       here             wl-pprint          flat form   broken form
       ---------------  -----------------  ----------  -----------
       line             line               " "         newline
       softline         linebreak          ""          newline
       linebreak        linebreak          ""          newline
       spaceOrLine      softline           " " if the next piece fits,
                                           otherwise a newline
       emptyOrLine      softbreak          "" if the next piece fits,
                                           otherwise a newline
       hardline         (none; prettyprinter's hardline)
       a </> b          a <$$> b           joined by `softline` (here)
       a <> spaceOrLine <> b               wl-pprint's a </> b
       a <> emptyOrLine <> b               wl-pprint's a <//> b

     So `text "a" </> text "b"` outside a group is "a\nb" here and "a b" in
     wl-pprint. The old names are kept because other libraries use them.
     ------------------------------------------------------------------ *)

  (* Same as `softline`: nothing when flattened, a newline otherwise. *)
  val linebreak : doc

  (* `group line`: a space if what follows (up to the next possible break)
     fits on the current line, otherwise a newline. wl-pprint's `softline`. *)
  val spaceOrLine : doc

  (* `group softline`: nothing if what follows fits, otherwise a newline.
     wl-pprint's `softbreak`. *)
  val emptyOrLine : doc

  (* ---- Alternatives ---- *)

  (* `flatAlt (broken, flat)` renders as `broken` when the enclosing group is
     laid out broken (or there is no enclosing group) and as `flat` when the
     enclosing group is flattened. Typical uses are a
     trailing comma that only appears in the multi-line layout,
     `flatAlt (text ",", empty)`, and leading-comma lists. *)
  val flatAlt : doc * doc -> doc

  (* `ifFlat (flat, broken)` is `flatAlt (broken, flat)`. *)
  val ifFlat : doc * doc -> doc

  (* ---- Column-aware layout (Leijen's definitions) ---- *)

  (* `column f` is `f k` where `k` is the column at which the document
     starts (0-based, in the renderer's measure). *)
  val column : (int -> doc) -> doc

  (* `nesting f` is `f i` where `i` is the current indentation level, i.e.
     the sum of the enclosing `nest` amounts (it may be negative). *)
  val nesting : (int -> doc) -> doc

  (* `align d` sets the indentation of `d` to the column where `d` starts,
     so that its later lines start under its first character. *)
  val align : doc -> doc

  (* `hang n d` is `align (nest n d)`: later lines are indented `n` columns
     relative to the column where `d` starts. *)
  val hang : int -> doc -> doc

  (* `indent n d` puts `n` spaces in front of `d` and indents all its lines
     by `n` relative to the current column. *)
  val indent : int -> doc -> doc

  (* `width d f` is `d <> f w` where `w` is the number of columns `d` took
     on its last line (end column minus start column; negative if `d` ended
     left of where it started). *)
  val width : doc -> (int -> doc) -> doc

  (* `fill n d` renders `d` and pads it with spaces on the right to `n`
     columns. A wider `d` is left alone. *)
  val fill : int -> doc -> doc

  (* `fillBreak n d` is like `fill`, but when `d` is wider than `n` it is
     followed by a `linebreak` at nesting `n`, so that what comes next
     starts in column `n` of the next line. *)
  val fillBreak : int -> doc -> doc

  (* ---- List combinators ---- *)

  (* `hcat ds` concatenates with nothing in between. *)
  val hcat : doc list -> doc

  (* `vcat ds` joins with `linebreak` (`softline`): nothing when flattened. *)
  val vcat : doc list -> doc

  (* `sep ds` is `group (vsep ds)`: all on one line separated by spaces if
     that fits, otherwise one per line. *)
  val sep : doc list -> doc

  (* `cat ds` is `group (vcat ds)`: all on one line with nothing in between
     if that fits, otherwise one per line. *)
  val cat : doc list -> doc

  (* `fillSep ds` joins with `spaceOrLine`: as many documents per line as
     fit, separated by spaces (paragraph filling). *)
  val fillSep : doc list -> doc

  (* `fillCat ds` joins with `emptyOrLine`: as many per line as fit, with
     nothing in between. *)
  val fillCat : doc list -> doc

  (* `punctuate p ds` appends `p` to every document except the last. *)
  val punctuate : doc -> doc list -> doc list

  (* `enclose (l, r) d` is `l <> d <> r`. *)
  val enclose : doc * doc -> doc -> doc

  (* `surround d (l, r)` is `l <> d <> r`; handy with `foldr`-style code
     where the middle is fixed. *)
  val surround : doc -> doc * doc -> doc

  val parens   : doc -> doc      (* (d) *)
  val brackets : doc -> doc      (* [d] *)
  val braces   : doc -> doc      (* {d} *)
  val angles   : doc -> doc      (* <d> *)
  val squotes  : doc -> doc      (* 'd' *)
  val dquotes  : doc -> doc      (* "d" *)

  (* `encloseSep (l, r, s) ds` puts the documents between `l` and `r`,
     separated by `s`. On one line if it fits; otherwise one per line, the
     separators leading and aligned under `l`:

       encloseSep (lbracket, rbracket, comma) [a, b, c]   =>   [a
                                                               ,b
                                                               ,c]
     `[]` gives `l <> r` and a singleton gives `l <> d <> r`. *)
  val encloseSep : doc * doc * doc -> doc list -> doc

  val list       : doc list -> doc   (* encloseSep (lbracket, rbracket, comma) *)
  val tupled     : doc list -> doc   (* encloseSep (lparen, rparen, comma) *)
  val semiBraces : doc list -> doc   (* encloseSep (lbrace, rbrace, semi) *)

  (* One-character documents. *)
  val lparen    : doc   val rparen   : doc
  val lbracket  : doc   val rbracket : doc
  val lbrace    : doc   val rbrace   : doc
  val langle    : doc   val rangle   : doc
  val squote    : doc   val dquote   : doc
  val comma     : doc   val semi     : doc
  val colon     : doc   val dot      : doc
  val space     : doc   val equals   : doc
  val backslash : doc

  (* ---- Documents from values ---- *)

  (* `string s` is `s` with every "\n" turned into a `hardline`, so the
     columns of each line are counted correctly. (`text` passes a newline
     through and counts it as one column.) Only "\n" is a line end: a
     "\r" before it stays in the text. *)
  val string : string -> doc

  (* `char c` is a one-character text; `char #"\n"` is `hardline`. *)
  val char : char -> doc

  (* `int n` is `text (Int.toString n)`, so negatives use SML's "~". *)
  val int : int -> doc

  (* `bool b` is `text "true"` or `text "false"`. *)
  val bool : bool -> doc

  (* `words s` splits at runs of whitespace (`Char.isSpace`) and gives one
     text per word; no empty words. *)
  val words : string -> doc list

  (* `reflow s` is `fillSep (words s)`: the words of `s` as a paragraph that
     is re-wrapped to the page width. *)
  val reflow : string -> doc

  (* ---- Rendering options ---- *)

  (* Layout options. `config w` is what `pretty w` uses: page width `w`,
     no ribbon limit, `utf8Width` as the measure, first-line fitting. *)
  type config
  val config : int -> config

  (* `withMeasure f c` measures each `text` with `f` instead of `utf8Width`.
     `f` must return a non-negative column count. Use `String.size` for
     bytes, or a display-width function (East Asian wide characters,
     combining marks) from a Unicode library. The spaces and indentation the
     renderer emits itself always count one column each. The result of `f`
     is not checked (a negative count makes everything fit), and an
     exception raised by `f`, or by a function given to `column`, `nesting`
     or `width`, passes through the renderer to the caller. *)
  val withMeasure : (string -> int) -> config -> config

  (* `withRibbon r c` additionally limits every line to `r` columns not
     counting its indentation: a group is flattened only if it stays within
     both the page width and `indentation + r`. This is Leijen's ribbon
     given as a column count instead of a fraction of the page width.
     A negative `r` is treated as 0. Any larger value is accepted: a ribbon
     of at least the page width, up to `Int.maxInt`, changes nothing. *)
  val withRibbon : int -> config -> config

  (* `withSmart true c` adds a look-ahead to the decision for every group,
     so that a group is not flattened when text hanging off it further down
     cannot fit. The rule, in full:

       Let the group start on a line whose indentation is n. Let L be the
       layout that has this group flat and everything after it laid out by
       the plain rule (the rule of `pretty`; see the notes at the end).
       The group is laid out flat iff none of these lines of L is too
       long: the current line, and every following line up to, but not
       including, the first one whose indentation is at most n (all the
       remaining lines if there is none). Otherwise it is laid out broken.

     A line is too long if it ends to the right of its limit: the page
     width, and under `withRibbon r` also its indentation + r. The
     indentation of a line is the column its first text starts in.

     Two properties follow. (1) The current line must fit, so a group that
     `pretty` breaks is broken here too. (2) If the plain layout of a
     document has no line that is too long, the smart layout is exactly the
     plain layout: smart mode only ever changes documents that overflow
     under `pretty`, and it cannot make a line wider than the page when
     `pretty` keeps every line within it.

     This is modelled on `layoutSmart` in Haskell's prettyprinter but is not
     the same function: there the rest of L is laid out by the smart rule
     itself and later releases use a different threshold than "indented at
     most n", so the two can differ on documents that overflow either way.
     The groups after the one being decided are laid out by the plain rule
     in L, but by this rule when the renderer reaches them.

     It costs more than the plain rule: one decision may scan many lines,
     so rendering can take time quadratic in the size of the document. *)
  val withSmart : bool -> config -> config

  (* `prettyWith c d` renders `d` under `c`; `pretty w = prettyWith (config w)`. *)
  val prettyWith : config -> doc -> string

  (* `prettyTo emit w d` renders like `pretty w d` but hands the output to
     `emit` piece by piece, in order, as soon as each piece is decided,
     instead of building one string. The concatenation of the pieces is
     exactly `pretty w d`. `prettyToWith` is the same with a `config`. *)
  val prettyTo : (string -> unit) -> int -> doc -> unit
  val prettyToWith : config -> (string -> unit) -> doc -> unit

  (* `renderCompact d` takes every break and writes no indentation at all:
     the shortest output that keeps the line structure. `flatAlt` uses its
     broken alternative, `nesting` sees 0, and `column` sees the UTF-8
     column. *)
  val renderCompact : doc -> string

  (* Number of UTF-8 code points in a string: every byte except the
     `10xxxxxx` continuation bytes (RFC 3629, section 3). Equals
     `String.size` on ASCII. The input is not validated: in a string that is
     not UTF-8, every byte outside 0x80-0xBF counts one column. *)
  val utf8Width : string -> int

  (* `debug d` shows the structure of a document on one line, for test
     failure messages, e.g.
       debug (group (text "a" <> line))  =  "Group (Cat (Text \"a\", Line))"
     Strings are escaped as SML literals. Functions under `column` and
     `nesting` are shown as `<fn>`; the derived combinators (`align`, `fill`
     and so on) are built from those and show up that way. Time and space
     are linear in the size of the result, and the stack does not grow
     with the depth of the document. *)
  val debug : doc -> string

  (* Notes on how layouts are chosen.

     - The plain rule (Wadler, "A prettier printer"; `best` in Leijen's
       wl-pprint). A group is laid out flat iff its flat form, followed by
       the first line of the best layout of what comes after it, ends
       within the limit of the current line (the page width; with a ribbon
       also indentation + ribbon). A group containing a `hardline` is never
       flat. Groups that come later on the same line are free to be flat or
       broken, so the condition is the same as: some choice of flat or
       broken for the later groups keeps the line within its limit. The
       renderer decides this exactly for every document, including those
       where a later part depends on the column it starts at (`column`,
       `width`, `fill`, `fillBreak`, `align`) and a later group fits only
       in its broken, wider form.

     - Cost of `pretty`, for a document of n nodes on a page w columns wide.
       The renderer makes one pass and asks one question per group that is
       not inside a group already laid out flat. A question walks forward
       until the line is full or a later group takes a break, so it passes
       at most w + 1 columns of text, together with whatever nodes take no
       columns on the way (empty texts, and the `group`, `nest` and `<>`
       nodes that lead to the next text).
         * Ordinary documents, where a bounded number of nodes separates
           one text or break from the next: O(n * w).
         * Worst case without `flatAlt`: O(n * n). It is reached by groups
           nested through `<>` with no text before the inner one, as in
           `group (group (group (..) <> a) <> b)`, when they do not fit:
           each level walks the chain below it. Groups wrapped around each
           other directly or through `nest` (`group (nest 2 (group d))`)
           are asked once.
         * With `flatAlt`, a question can need a second, exact pass when a
           later group has two forms of different width and no break. That
           pass tracks every column the line can be at (at most w + 1 of
           them), so it costs up to w + 1 times the first one, times the
           nesting depth of such later groups. If in addition documents
           made by `column`, `width`, `fill`, `fillBreak` or `align` are
           nested inside one another there, each level is examined once
           per column, and the cost can grow exponentially with that
           nesting depth.
       `withSmart` adds to this; see there.

     - Stack. The renderer and every check are loops over explicit work
       lists: their stack use does not grow with the size or depth of the
       document (the exact pass recurses once per tracked column, so at
       most w + 1 deep). `hsep`, `vsep` and the other list combinators
       recurse once per list element when they build a document. *)
end
