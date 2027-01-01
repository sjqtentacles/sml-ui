(* pretty.sml

   Implementation of the Wadler/Leijen prettier-printer (signature PRETTY).

   References:
     P. Wadler, "A prettier printer" (1998), sections 2-3: `group x` is the
       choice between the flattened `x` and `x`, taken by whether the first
       line fits.
     D. Leijen, "PPrint, a prettier printer" (wl-pprint documentation): the
       `column`/`nesting` primitives, the ribbon, and the definitions of
       `align`, `hang`, `indent`, `width`, `fill`, `fillBreak`, `encloseSep`
       and the list combinators, which are restated here from that text.
     Haskell `prettyprinter` documentation, `layoutSmart`: the idea of
       looking past the first line (`withSmart`; the rule used here is
       stated in pretty.sig and is not the same function).

   The renderer (`go`) keeps a work list of `(indent, mode, doc)` triples,
   the current column `k` and the indentation `n` of the current line, and
   emits each fragment as soon as it is decided. A `group` in `Break` mode
   is laid out flat when `fits` says so and broken otherwise; a `group`
   already in `Flat` mode stays flat without a check. `fits` is exact with
   respect to Wadler's rule: a quick walk that settles every document
   without `flatAlt`, and a search over sets of columns for the rest. All
   of it is loops over explicit work lists. Costs are in the notes at the
   end of pretty.sig. Rendering is deterministic. *)

structure Pretty :> PRETTY =
struct

  datatype doc =
      Nil
    | Text of string
    | Line                 (* space when flat, newline when broken *)
    | SoftLine             (* nothing when flat, newline when broken *)
    | HardLine             (* always a newline; forces enclosing group to break *)
    | Cat of doc * doc
    | Nest of int * doc
    | Group of doc
    | FlatAlt of doc * doc (* (broken, flat) *)
    | Column of int -> doc
    | Nesting of int -> doc

  val empty = Nil
  fun text s = Text s
  val line = Line
  val softline = SoftLine
  val hardline = HardLine
  fun nest n d = Nest (n, d)
  fun group d = Group d
  fun concat (a, b) = Cat (a, b)

  infixr 6 <>
  infixr 6 <+>
  infixr 6 </>
  fun a <> b = Cat (a, b)
  fun a <+> b = Cat (a, Cat (Text " ", b))
  fun a </> b = Cat (a, Cat (SoftLine, b))

  fun hsep [] = Nil
    | hsep [d] = d
    | hsep (d :: ds) = Cat (d, Cat (Text " ", hsep ds))

  fun vsep [] = Nil
    | vsep [d] = d
    | vsep (d :: ds) = Cat (d, Cat (Line, vsep ds))

  datatype mode = Flat | Break

  fun spaces n = CharVector.tabulate (Int.max (n, 0), fn _ => #" ")

  (* Columns taken by a text: its UTF-8 code points, i.e. every byte that is
     not a 10xxxxxx continuation byte (RFC 3629, section 3). For ASCII this
     is String.size. *)
  fun utf8Width s =
    CharVector.foldl
      (fn (c, n) => if c >= #"\128" andalso c < #"\192" then n else n + 1) 0 s

  (* ---- names shared with / mapped to wl-pprint ---- *)

  val linebreak = SoftLine
  val spaceOrLine = Group Line
  val emptyOrLine = Group SoftLine

  fun flatAlt (broken, flat) = FlatAlt (broken, flat)
  fun ifFlat (flat, broken) = FlatAlt (broken, flat)

  (* ---- column-aware layout (definitions as in Leijen's documentation) ---- *)

  fun column f = Column f
  fun nesting f = Nesting f

  fun align d = Column (fn k => Nesting (fn i => Nest (k - i, d)))
  fun hang n d = align (Nest (n, d))
  fun indent n d = hang n (Cat (Text (spaces n), d))
  fun width d f = Column (fn k1 => Cat (d, Column (fn k2 => f (k2 - k1))))
  fun fill n d =
    width d (fn w => if w >= n then Nil else Text (spaces (n - w)))
  fun fillBreak n d =
    width d (fn w => if w > n then Nest (n, SoftLine)
                     else Text (spaces (n - w)))

  (* ---- list combinators ---- *)

  (* Right-nested join, like `hsep`/`vsep`: [] is empty, [d] is d. *)
  fun joinWith _ [] = Nil
    | joinWith _ [d] = d
    | joinWith s (d :: ds) = Cat (d, Cat (s, joinWith s ds))

  fun hcat [] = Nil
    | hcat [d] = d
    | hcat (d :: ds) = Cat (d, hcat ds)
  fun vcat ds = joinWith SoftLine ds
  fun sep ds = Group (vsep ds)
  fun cat ds = Group (vcat ds)
  fun fillSep ds = joinWith spaceOrLine ds
  fun fillCat ds = joinWith emptyOrLine ds

  fun punctuate _ [] = []
    | punctuate _ [d] = [d]
    | punctuate p (d :: ds) = Cat (d, p) :: punctuate p ds

  fun enclose (l, r) d = Cat (l, Cat (d, r))
  fun surround d (l, r) = Cat (l, Cat (d, r))

  val lparen = Text "("     val rparen = Text ")"
  val lbracket = Text "["   val rbracket = Text "]"
  val lbrace = Text "{"     val rbrace = Text "}"
  val langle = Text "<"     val rangle = Text ">"
  val squote = Text "'"     val dquote = Text "\""
  val comma = Text ","      val semi = Text ";"
  val colon = Text ":"      val dot = Text "."
  val space = Text " "      val equals = Text "="
  val backslash = Text "\\"

  val parens = enclose (lparen, rparen)
  val brackets = enclose (lbracket, rbracket)
  val braces = enclose (lbrace, rbrace)
  val angles = enclose (langle, rangle)
  val squotes = enclose (squote, squote)
  val dquotes = enclose (dquote, dquote)

  fun encloseSep (l, r, _) [] = Cat (l, r)
    | encloseSep (l, r, _) [d] = Cat (l, Cat (d, r))
    | encloseSep (l, r, s) (d :: ds) =
        align (Cat (cat (Cat (l, d) :: map (fn x => Cat (s, x)) ds), r))

  val list = encloseSep (lbracket, rbracket, comma)
  val tupled = encloseSep (lparen, rparen, comma)
  val semiBraces = encloseSep (lbrace, rbrace, semi)

  (* ---- documents from values ---- *)

  fun string s =
    joinWith HardLine (map Text (String.fields (fn c => c = #"\n") s))
  fun char #"\n" = HardLine
    | char c = Text (String.str c)
  fun int n = Text (Int.toString n)
  fun bool b = Text (if b then "true" else "false")
  fun words s = map Text (String.tokens Char.isSpace s)
  fun reflow s = fillSep (words s)

  (* ---- rendering ---- *)

  type config =
    { width : int, ribbon : int option, measure : string -> int, smart : bool }

  fun config w : config =
    { width = w, ribbon = NONE, measure = utf8Width, smart = false }
  fun withMeasure f ({width, ribbon, smart, ...} : config) : config =
    { width = width, ribbon = ribbon, measure = f, smart = smart }
  fun withRibbon r ({width, measure, smart, ...} : config) : config =
    { width = width, ribbon = SOME (Int.max (r, 0)), measure = measure,
      smart = smart }
  fun withSmart b ({width, ribbon, measure, ...} : config) : config =
    { width = width, ribbon = ribbon, measure = measure, smart = b }

  (* ---- the fit check ----

     Rule (Wadler, "A prettier printer", section 2; Leijen's `best`): a
     group is laid out flat iff its flat form, followed by the first line of
     the best layout of what comes after it, stays within the limit of the
     current line. A group that comes later on the same line is itself free
     to be flat or broken, and its best layout is chosen by the same rule,
     so the condition is equivalent to: SOME choice of flat or broken for
     the later groups keeps the line within the limit. (If a choice exists,
     taking each later group flat whenever a choice with it flat exists
     finds one, and that is what the rule does.)

     `quick` walks the later groups broken, exactly as the first release
     did. That walk ends at the first break a later group takes, and is
     itself one of the possible choices, so reaching a break (or the end of
     the document) within the limit is a definite yes. If it overflows
     before any break, every other choice overflows at the same place,
     because up to there a flat group and a broken group produce the same
     text, unless a `flatAlt` was met in broken mode: that is the only
     construct whose text differs between the two modes. So `quick` answers
     1 (fits), 0 (does not fit) or 2 (overflowed after a broken `flatAlt`:
     undecided), and only the last case needs the exact search below.
     Documents without `flatAlt` never reach it.

     In `Flat` mode a `HardLine` cannot fit, which forces its enclosing
     group to break. `ov` is the answer to give on overflow (0 or 2). *)

  datatype frame =
      X of int * mode * doc
    | Tail of (int * mode * doc) list
      (* the renderer's own work list, unwrapped one entry at a time *)
    | Other of int list * int * doc
      (* behind the broken form of a later group: the columns it started
         from, so that its flat form can be walked from them next *)
    | Join of int list
      (* behind the flat form: the end columns of the broken form *)
    | Each of int list * int * mode * (int -> doc) * int list
      (* behind one instance of a `column` function: the start columns
         still to do, and the end columns collected so far *)

  (* Sets of columns are strictly ascending lists. These two recurse once
     per column, so at most page width + 1 deep. *)
  fun union (xs, []) = xs
    | union ([], ys) = ys
    | union (xs as x :: xt, ys as y :: yt) =
        if x < y then x :: union (xt, ys)
        else if y < x then y :: union (xs, yt)
        else x :: union (xt, yt)

  (* Move every column `w` to the right and drop those past `lim`. *)
  fun shift (_, _, []) = []
    | shift (lim, w, k :: ks) =
        if k + w > lim then [] else (k + w) :: shift (lim, w, ks)

  (* `group (group x)` and `group (nest j (group x))` ask the same question
     twice: the check for the inner group starts at the same column, with
     the same indentation and the same work behind it. After a group has
     been found not to fit, the groups wrapped around its content, directly
     or through `nest`, are therefore dropped without asking again.
     `ungroup (i, x)` gives what is left and the indentation it has. *)
  fun ungroup (i, Group x) = ungroup (i, x)
    | ungroup (i, Nest (j, x)) = ungroup (i + j, x)
    | ungroup (i, x) = (i, x)

  fun prettyToWith ({width = pw, ribbon, measure, smart} : config) emit doc =
    let
      (* Rightmost column a line indented by `n` (>= 0) may reach. Written
         so that no sum or difference can overflow. *)
      fun limit n =
        case ribbon of
            NONE => pw
          | SOME r => if pw <= n orelse r >= pw - n then pw else n + r

      (* The item being looked at travels unpacked in the arguments
         (`i`, `md`, `d`) and only what is put aside goes on the list: that
         halves the allocation of the walk, which is most of its cost.
         On entry k <= lim. *)
      fun quick (lim, k, ov, i, md, d, rest) =
        (case d of
             Nil => quickNext (lim, k, ov, rest)
           | Text s =>
               let val k' = k + measure s
               in if k' > lim then ov else quickNext (lim, k', ov, rest) end
           | Line =>
               (case md of
                    Flat => if k + 1 > lim then ov
                            else quickNext (lim, k + 1, ov, rest)
                  | Break => 1)
           | SoftLine =>
               (case md of
                    Flat => quickNext (lim, k, ov, rest)
                  | Break => 1)
           | HardLine => (case md of Flat => 0 | Break => 1)
           | Cat (x, y) =>
               (* a text or `line` on the left needs no list cell *)
               (case x of
                    Text s =>
                      let val k' = k + measure s
                      in if k' > lim then ov
                         else quick (lim, k', ov, i, md, y, rest)
                      end
                  | Line =>
                      (case md of
                           Flat => if k + 1 > lim then ov
                                   else quick (lim, k + 1, ov, i, md, y, rest)
                         | Break => 1)
                  | _ => quick (lim, k, ov, i, md, x, (i, md, y) :: rest))
           | Nest (j, x) => quick (lim, k, ov, i + j, md, x, rest)
           | Group x => quick (lim, k, ov, i, md, x, rest)
           | FlatAlt (b, f) =>
               (case md of
                    Flat => quick (lim, k, ov, i, md, f, rest)
                  | Break => quick (lim, k, 2, i, md, b, rest))
           | Column f => quick (lim, k, ov, i, md, f k, rest)
           | Nesting f => quick (lim, k, ov, i, md, f i, rest))
      and quickNext (lim, k, ov, wl) =
        (case wl of
             [] => 1
           | (i, md, d) :: rest => quick (lim, k, ov, i, md, d, rest))

      (* The exact search: is there a choice for the later groups that
         reaches a taken break, or the end of the document, within `lim`?
         It walks the work list once, carrying the set `s` of all columns
         the walk can be at (one column per surviving choice; at most
         lim + 1 of them, which is what keeps the search from doubling at
         every later group). A later group is walked broken first, then flat
         from the same start columns, and the two sets of end columns are
         joined. A `column` function is applied to each start column
         separately. `nf` counts the frames on the work list; with an empty
         set and no frame left nothing can fit. All columns in `s` are
         within `lim`. *)
      fun ex (lim, s, nf, wl) =
        (case s of
             [] => nf > 0 andalso skip (lim, nf, wl)
           | k1 :: ks =>
               (case wl of
                    [] => true
                  | X (i, md, d) :: rest =>
                      (case d of
                           Nil => ex (lim, s, nf, rest)
                         | Text t => ex (lim, shift (lim, measure t, s), nf, rest)
                         | Line =>
                             (case md of
                                  Flat => ex (lim, shift (lim, 1, s), nf, rest)
                                | Break => true)
                         | SoftLine =>
                             (case md of
                                  Flat => ex (lim, s, nf, rest)
                                | Break => true)
                         | HardLine =>
                             (case md of
                                  Flat => ex (lim, [], nf, rest)
                                | Break => true)
                         | Cat (x, y) =>
                             ex (lim, s, nf, X (i, md, x) :: X (i, md, y) :: rest)
                         | Nest (j, x) => ex (lim, s, nf, X (i + j, md, x) :: rest)
                         | Group x =>
                             (case md of
                                  Flat => ex (lim, s, nf, X (i, Flat, x) :: rest)
                                | Break =>
                                    ex (lim, s, nf + 1,
                                        X (i, Break, x) :: Other (s, i, x) :: rest))
                         | FlatAlt (b, f) =>
                             ex (lim, s, nf,
                                 X (i, md, case md of Flat => f | Break => b) :: rest)
                         | Column f =>
                             (case ks of
                                  [] => ex (lim, s, nf, X (i, md, f k1) :: rest)
                                | _ =>
                                    ex (lim, [k1], nf + 1,
                                        X (i, md, f k1)
                                        :: Each (ks, i, md, f, []) :: rest))
                         | Nesting f => ex (lim, s, nf, X (i, md, f i) :: rest))
                  | Tail [] :: _ => true
                  | Tail ((i, md, d) :: tl) :: _ =>
                      ex (lim, s, nf, [X (i, md, d), Tail tl])
                  | Other (s0, i, x) :: rest =>
                      ex (lim, s0, nf, X (i, Flat, x) :: Join s :: rest)
                  | Join s1 :: rest => ex (lim, union (s, s1), nf - 1, rest)
                  | Each ([], _, _, _, acc) :: rest =>
                      ex (lim, union (s, acc), nf - 1, rest)
                  | Each (k :: more, i, md, f, acc) :: rest =>
                      ex (lim, [k], nf,
                          X (i, md, f k)
                          :: Each (more, i, md, f, union (s, acc)) :: rest)))
      (* Every choice so far has overflowed: drop work up to the nearest
         frame and go on with the alternative it holds. *)
      and skip (lim, nf, wl) =
        (case wl of
             [] => false
           | Other (s0, i, x) :: rest =>
               ex (lim, s0, nf, X (i, Flat, x) :: Join [] :: rest)
           | Join s1 :: rest => ex (lim, s1, nf - 1, rest)
           | Each ([], _, _, _, acc) :: rest => ex (lim, acc, nf - 1, rest)
           | Each (k :: more, i, md, f, acc) :: rest =>
               ex (lim, [k], nf,
                   X (i, md, f k) :: Each (more, i, md, f, acc) :: rest)
           | _ :: rest => skip (lim, nf, rest))

      (* Does the group with content `x` and indentation `i` fit flat at
         column `k`, with `rest` behind it? *)
      fun fits (lim, k, i, x, rest) =
        k <= lim andalso
        (case quick (lim, k, 0, i, Flat, x, rest) of
             1 => true
           | 0 => false
           | _ => ex (lim, [k], 0, [X (i, Flat, x), Tail rest]))

      (* The look-ahead of `withSmart`. It lays the work list out by the
         plain rule without emitting anything, starting at column `k` of a
         line whose limit is `lim`, and answers whether every line stays
         within its limit up to the first taken break whose indentation is
         at most `m` (or the end of the document). *)
      fun look (m, lim, k, i, md, d, rest) =
        k <= lim andalso
        (case d of
             Nil => lookNext (m, lim, k, rest)
           | Text s => lookNext (m, lim, k + measure s, rest)
           | Line =>
               (case md of
                    Flat => lookNext (m, lim, k + 1, rest)
                  | Break => lookLine (m, i, rest))
           | SoftLine =>
               (case md of
                    Flat => lookNext (m, lim, k, rest)
                  | Break => lookLine (m, i, rest))
           | HardLine => lookLine (m, i, rest)
           | Cat (x, y) => look (m, lim, k, i, md, x, (i, md, y) :: rest)
           | Nest (j, x) => look (m, lim, k, i + j, md, x, rest)
           | Group x =>
               (case md of
                    Flat => look (m, lim, k, i, Flat, x, rest)
                  | Break =>
                      look (m, lim, k, i,
                            if fits (lim, k, i, x, rest) then Flat else Break,
                            x, rest))
           | FlatAlt (b, f) =>
               look (m, lim, k, i, md, case md of Flat => f | Break => b, rest)
           | Column f => look (m, lim, k, i, md, f k, rest)
           | Nesting f => look (m, lim, k, i, md, f i, rest))
      and lookNext (m, lim, k, wl) =
        k <= lim andalso
        (case wl of
             [] => true
           | (i, md, d) :: rest => look (m, lim, k, i, md, d, rest))
      and lookLine (m, i, rest) =
        i <= m orelse
        (let val i' = Int.max (i, 0) in lookNext (m, limit i', i', rest) end)

      (* The renderer. `n` is the indentation of the current line (never
         negative) and `k` the current column; the current item is unpacked
         as in `quick`. A negative net indent emits no spaces, so the
         column is then 0. *)
      (* Emit a newline and the indentation `i`; gives the new column. *)
      fun break i =
        if i <= 0 then (emit "\n"; 0)
        else (emit (CharVector.tabulate (i + 1, fn 0 => #"\n" | _ => #" ")); i)

      fun go (n, k, i, md, d, rest) =
        (case d of
             Nil => next (n, k, rest)
           | Text s => (emit s; next (n, k + measure s, rest))
           | Cat (x, y) =>
               (case x of
                    Text s => (emit s; go (n, k + measure s, i, md, y, rest))
                  | Line =>
                      (case md of
                           Flat => (emit " "; go (n, k + 1, i, md, y, rest))
                         | Break =>
                             let val c = break i in go (c, c, i, md, y, rest) end)
                  | _ => go (n, k, i, md, x, (i, md, y) :: rest))
           | Nest (j, x) => go (n, k, i + j, md, x, rest)
           | Line =>
               (case md of
                    Flat => (emit " "; next (n, k + 1, rest))
                  | Break => newline (i, rest))
           | SoftLine =>
               (case md of
                    Flat => next (n, k, rest)
                  | Break => newline (i, rest))
           | HardLine => newline (i, rest)
           | Group x =>
               (case md of
                    Flat => go (n, k, i, Flat, x, rest)
                  | Break =>
                      let
                        val lim = limit n
                      in
                        if fits (lim, k, i, x, rest)
                           andalso (not smart
                                    orelse look (n, lim, k, i, Flat, x, rest))
                        then go (n, k, i, Flat, x, rest)
                        else
                          let val (i', x') = ungroup (i, x)
                          in go (n, k, i', Break, x', rest) end
                      end)
           | FlatAlt (b, f) =>
               go (n, k, i, md, case md of Flat => f | Break => b, rest)
           | Column f => go (n, k, i, md, f k, rest)
           | Nesting f => go (n, k, i, md, f i, rest))
      and next (n, k, wl) =
        (case wl of
             [] => ()
           | (i, md, d) :: rest => go (n, k, i, md, d, rest))
      and newline (i, rest) = let val c = break i in next (c, c, rest) end
    in
      go (0, 0, 0, Break, doc, [])
    end

  (* `budget (d, n)` is n minus the number of nodes of `d`, or 0 if `d` has
     at least n nodes. It looks at no more than n nodes, recurses no deeper
     than n (and not at all along a chain of `<>` with leaves on the left),
     and does not call `column` or `nesting` functions. *)
  fun budget (d, n) =
    if n <= 0 then 0
    else
      (case d of
           Cat (x, y) =>
             (case x of
                  Cat _ => budget (y, budget (x, n - 1))
                | Nest _ => budget (y, budget (x, n - 1))
                | Group _ => budget (y, budget (x, n - 1))
                | FlatAlt _ => budget (y, budget (x, n - 1))
                | _ => budget (y, n - 2))
         | Nest (_, x) => budget (x, n - 1)
         | Group x => budget (x, n - 1)
         | FlatAlt (x, y) => budget (y, budget (x, n - 1))
         | _ => n - 1)

  (* Building the string. A document of fewer than 512 nodes keeps its
     pieces in a list and joins them once, as the first release did. A
     larger one copies them into a buffer and joins the full buffers at the
     end: keeping every piece of a large document in a list makes the
     collector trace millions of small objects again and again, and
     measured, that alone cost more than the layout. The choice is made
     before rendering because a renderer that can switch on the way was
     measurably slower for every piece. *)
  fun prettyWith cfg doc =
    if budget (doc, 512) > 0
    then
      let
        val acc = ref []
      in
        prettyToWith cfg (fn s => acc := s :: !acc) doc;
        String.concat (rev (!acc))
      end
    else
      let
        val cap = 1024
        val buf = CharArray.array (cap, #" ")
        val pos = ref 0
        val chunks = ref []   (* full buffers and long pieces, newest first *)
        fun flush () =
          if !pos = 0 then ()
          else
            ( chunks := CharArraySlice.vector
                          (CharArraySlice.slice (buf, 0, SOME (!pos))) :: !chunks
            ; pos := 0 )
        fun emit s =
          let
            val n = size s
            val p = !pos
          in
            if n <= cap - p
            then (CharArray.copyVec {src = s, dst = buf, di = p}; pos := p + n)
            else if n > cap div 4 then (flush (); chunks := s :: !chunks)
            else (flush (); CharArray.copyVec {src = s, dst = buf, di = 0};
                  pos := n)
          end
      in
        prettyToWith cfg emit doc;
        flush ();
        String.concat (rev (!chunks))
      end

  fun pretty w doc = prettyWith (config w) doc
  fun prettyTo emit w doc = prettyToWith (config w) emit doc

  fun renderCompact doc =
    let
      fun go (_, [], acc) = String.concat (rev acc)
        | go (k, d :: rest, acc) =
            (case d of
                 Nil => go (k, rest, acc)
               | Text s => go (k + utf8Width s, rest, s :: acc)
               | Line => go (0, rest, "\n" :: acc)
               | SoftLine => go (0, rest, "\n" :: acc)
               | HardLine => go (0, rest, "\n" :: acc)
               | Cat (x, y) => go (k, x :: y :: rest, acc)
               | Nest (_, x) => go (k, x :: rest, acc)
               | Group x => go (k, x :: rest, acc)
               | FlatAlt (b, _) => go (k, b :: rest, acc)
               | Column f => go (k, f k :: rest, acc)
               | Nesting f => go (k, f 0 :: rest, acc))
    in
      go (0, [doc], [])
    end

  (* One pass with an explicit work list; the pieces are collected and
     concatenated once, so the cost is linear in the size of the result. *)
  datatype piece = P of doc | S of string

  fun debug doc =
    let
      fun go ([], acc) = String.concat (rev acc)
        | go (S s :: rest, acc) = go (rest, s :: acc)
        | go (P d :: rest, acc) =
            (case d of
                 Nil => go (rest, "Nil" :: acc)
               | Text s =>
                   go (rest, "\"" :: String.toString s :: "Text \"" :: acc)
               | Line => go (rest, "Line" :: acc)
               | SoftLine => go (rest, "SoftLine" :: acc)
               | HardLine => go (rest, "HardLine" :: acc)
               | Cat (x, y) =>
                   go (P x :: S ", " :: P y :: S ")" :: rest, "Cat (" :: acc)
               | Nest (j, x) =>
                   go (P x :: S ")" :: rest,
                       ", " :: Int.toString j :: "Nest (" :: acc)
               | Group x => go (P x :: S ")" :: rest, "Group (" :: acc)
               | FlatAlt (b, f) =>
                   go (P b :: S ", " :: P f :: S ")" :: rest, "FlatAlt (" :: acc)
               | Column _ => go (rest, "Column <fn>" :: acc)
               | Nesting _ => go (rest, "Nesting <fn>" :: acc))
    in
      go ([P doc], [])
    end

end
