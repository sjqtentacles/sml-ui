(* text_layout.sml - implementation of TEXT_LAYOUT.

   All arithmetic is in integer pixels over a bitmap font, so output is exact
   and byte-identical across MLton and Poly/ML.  A grapheme cluster's pixel
   width is its Unicode display-width (cells) times the font's monospace cell
   advance. *)

structure TextLayout :> TEXT_LAYOUT =
struct
  type font = Font.font
  type glyphpos = { ch : string, x : int, y : int, w : int }
  type line = { y : int, width : int, glyphs : glyphpos list }
  type layout = { width : int, height : int, lines : line list }

  fun cellWidth font = Font.advance font #" "

  (* Replace every byte that is not part of a valid UTF-8 sequence by U+FFFD, so
     that segmentation cannot raise.  Valid text is returned unchanged. *)
  fun sanitize s =
    let
      val n = size s
      fun valid t = (ignore (Unicode.decodeUtf8 t); true)
                    handle Unicode.Malformed _ => false
      fun seqLen c =
        let val b = Char.ord c
        in if b < 0x80 then 1 else if b < 0xC0 then 0 else if b < 0xE0 then 2
           else if b < 0xF0 then 3 else if b < 0xF8 then 4 else 0
        end
      fun go (i, acc) =
        if i >= n then String.concat (rev acc)
        else
          let val k = seqLen (String.sub (s, i))
          in
            if k > 0 andalso i + k <= n andalso valid (String.substring (s, i, k))
            then go (i + k, String.substring (s, i, k) :: acc)
            else go (i + 1, "\239\191\189" :: acc)
          end
    in
      if valid s then s else go (0, [])
    end

  fun clusters s = Unicode.graphemes (sanitize s)

  (* C0 and C1 controls take no cell; a tab still counts as one. *)
  fun codepointCells cp =
    if (cp < 0x20 andalso cp <> 0x09) orelse (cp >= 0x7F andalso cp <= 0x9F)
    then 0
    else Unicode.width cp

  fun isRegional cp = cp >= 0x1F1E6 andalso cp <= 0x1F1FF

  (* codepoints that U+FE0F can turn into a (2-cell) emoji: # * 0-9, (c), (r)
     and the symbols from U+203C on *)
  fun isEmojiBase cp =
    cp = 0x23 orelse cp = 0x2A orelse (cp >= 0x30 andalso cp <= 0x39)
    orelse cp = 0xA9 orelse cp = 0xAE orelse cp >= 0x203C

  (* Display width in cells of one (valid) grapheme cluster.  The cluster is
     drawn as one unit, so it is as wide as its widest codepoint; a flag (pair of
     regional indicators) and an emoji-presentation sequence are 2 cells. *)
  fun cells g =
    let
      val cps = Unicode.decodeUtf8 g
      val widest = List.foldl (fn (cp, a) => Int.max (a, codepointCells cp)) 0 cps
      val flag = length (List.filter isRegional cps) >= 2
      val emoji = case cps of
                    base :: 0xFE0F :: _ => isEmojiBase base andalso widest > 0
                  | _ => false
    in if flag orelse emoji then 2 else widest end

  fun clusterWidth font g = cells g * cellWidth font

  (* Width of one (newline-free) text line in pixels. *)
  fun textWidth font s =
    List.foldl (fn (g, a) => a + clusterWidth font g) 0 (clusters s)

  val graphemeWidth = textWidth

  (* Split at hard line breaks: "\n" or "\r\n". *)
  fun paragraphs s =
    let
      fun dropCR ln =
        if String.isSuffix "\r" ln then String.substring (ln, 0, size ln - 1) else ln
      fun go [] = []
        | go [last] = [last]               (* no "\n" follows the last one *)
        | go (ln :: rest) = dropCR ln :: go rest
    in go (String.fields (fn c => c = #"\n") s) end

  fun measure font s =
    if s = "" then (0, 0)
    else
      let
        val ls = paragraphs s
        val w = List.foldl (fn (ln, a) => Int.max (a, textWidth font ln)) 0 ls
        val h = Font.height font * length ls
      in (w, h) end

  (* ---- wrapping ---- *)

  (* A token is a maximal run of spaces (Sp) or of non-space clusters (Wd); each
     cluster is paired with its pixel width. *)
  datatype tok = Sp of (string * int) list | Wd of (string * int) list

  fun isSpace g = (g = " ")

  fun tokenize font s =
    let
      val gs = map (fn g => (g, clusterWidth font g)) (clusters s)
      (* group consecutive clusters of the same space-ness *)
      fun group [] = []
        | group ((g, w) :: rest) =
            let
              val sp = isSpace g
              fun take acc [] = (rev acc, [])
                | take acc ((g', w') :: r) =
                    if isSpace g' = sp then take ((g', w') :: acc) r
                    else (rev acc, (g', w') :: r)
              val (run, rest') = take [(g, w)] rest
            in
              (if sp then Sp run else Wd run) :: group rest'
            end
    in group gs end

  fun runWidth clusters = List.foldl (fn ((_, w), a) => a + w) 0 clusters

  (* Lay out one paragraph (no embedded newlines) into a list of lines whose y
     is provisionally 0 (assigned globally afterwards). *)
  fun layoutPara (maxWidth : int) (toks : tok list) : line list =
    let
      (* Append `clusters` to the current line starting at curX, with no
         breaking (caller guarantees they fit). *)
      fun emit (cur, curX) clusters =
        List.foldl
          (fn ((ch, w), (gs, x)) => (gs @ [{ ch = ch, x = x, y = 0, w = w }], x + w))
          (cur, curX) clusters

      fun finish (lines, cur, curX) =
        { y = 0, width = curX, glyphs = cur } :: lines

      (* Force-break a word across lines, cluster by cluster. *)
      fun forceBreak (lines, cur, curX) [] = (lines, cur, curX)
        | forceBreak (lines, cur, curX) ((ch, w) :: rest) =
            if cur <> [] andalso curX + w > maxWidth
            then forceBreak (finish (lines, cur, curX), [], 0) ((ch, w) :: rest)
            else forceBreak (lines, cur @ [{ ch = ch, x = curX, y = 0, w = w }], curX + w) rest

      (* Append as many of `spaces` as fit on the current line. *)
      fun emitFitting (cur, curX) [] = (cur, curX)
        | emitFitting (cur, curX) ((ch, w) :: rest) =
            if curX + w > maxWidth then (cur, curX)
            else emitFitting (emit (cur, curX) [(ch, w)]) rest

      (* Walk tokens.  `sep` is the pending separator spaces (emitted if the next
         word stays on this line or the paragraph ends; dropped at a wrap
         boundary). *)
      fun go (lines, cur, curX, sep) [] =
            let val (cur', curX') = emitFitting (cur, curX) sep
            in rev (finish (lines, cur', curX')) end
        | go (lines, cur, curX, _) (Sp run :: rest) =
            (* A line is only empty at the start of the paragraph: these spaces
               are its indentation. *)
            if cur = [] then
              let val (cur', curX') = emitFitting (cur, curX) run
              in go (lines, cur', curX', []) rest end
            else go (lines, cur, curX, run) rest
        | go (lines, cur, curX, sep) (Wd word :: rest) =
            let val ww = runWidth word in
              if cur = [] then
                (if ww <= maxWidth then
                   let val (cur', curX') = emit ([], 0) word
                   in go (lines, cur', curX', []) rest end
                 else
                   let val (lines', cur', curX') = forceBreak (lines, [], 0) word
                   in go (lines', cur', curX', []) rest end)
              else
                let val sepW = runWidth sep in
                  if curX + sepW + ww <= maxWidth then
                    let
                      val (cur1, x1) = emit (cur, curX) sep
                      val (cur2, x2) = emit (cur1, x1) word
                    in go (lines, cur2, x2, []) rest end
                  else
                    (* wrap: drop sep, start a new line with this word *)
                    let val lines1 = finish (lines, cur, curX) in
                      if ww <= maxWidth then
                        let val (cur', curX') = emit ([], 0) word
                        in go (lines1, cur', curX', []) rest end
                      else
                        let val (lines', cur', curX') = forceBreak (lines1, [], 0) word
                        in go (lines', cur', curX', []) rest end
                    end
                end
            end
    in
      go ([], [], 0, []) toks
    end

  fun wrap { font, maxWidth, lineHeight } s =
    if s = "" then { width = 0, height = 0, lines = [] }
    else
      let
        val lh = case lineHeight of SOME n => n | NONE => Font.height font
        val paras = paragraphs s
        val rawLines = List.concat (map (fn p => layoutPara maxWidth (tokenize font p)) paras)
        (* assign y per line and to each glyph *)
        fun place i ({ width, glyphs, ... } : line) =
          let
            val y = i * lh
            val gs = map (fn { ch, x, w, ... } : glyphpos => { ch = ch, x = x, y = y, w = w }) glyphs
          in { y = y, width = width, glyphs = gs } end
        fun indexed (_, []) = []
          | indexed (i, ln :: rest) = place i ln :: indexed (i + 1, rest)
        val lines = indexed (0, rawLines)
        val w = List.foldl (fn ({ width, ... } : line, a) => Int.max (a, width)) 0 lines
        val h = length lines * lh
      in { width = w, height = h, lines = lines } end
end
