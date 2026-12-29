(* test_label.sml  -  golden-checksum + layout tests for the Label widget and
   the Panel container (the layout-engine smoke). *)

structure LabelTests =
struct
  open Support

  fun run () =
    let
      val w = Ui.Label "HELLO"
      val csLabel = shot (120, 40) Ui.init noInput w

      (* a Panel laying out three labels in a column via sml-layout *)
      val panel = Ui.Panel
        { dir = Layout.Column, gap = 4.0
        , children = [Ui.Label "ALPHA", Ui.Label "BETA", Ui.Label "GAMMA"] }
      val csPanel = shot (160, 120) Ui.init noInput panel

      (* a label produces no events and never mutates state *)
      val { events, state, ... } = Ui.render (config (120, 40)) Ui.init noInput w
    in
      section "label";
      checkString "label HELLO golden"  ("805AFD15", csLabel);
      checkString "panel of labels golden" ("0F7FEA8D", csPanel);
      checkInt    "label fires no events" (0, length events);
      checkBool   "label leaves focus unset" (true, Ui.focusOf state = NONE);

      (* text uses the config's font: lower case and signs are not lost *)
      checkBool   "lower case differs from upper case" (true,
        shot (200, 40) Ui.init noInput (Ui.Label "save")
          <> shot (200, 40) Ui.init noInput (Ui.Label "SAVE"));
      checkBool   "signs are drawn" (true,
        inked (60, 40) Ui.init (Ui.Label "&?") (0, 0, 60, 40) > 0);
      let
        (* a one-glyph font, 8 wide with a 9 px advance and 4 high *)
        val wide = Font.parseBdf (String.concatWith "\n"
          [ "STARTFONT 2.1", "FONT wide", "SIZE 4 75 75", "FONTBOUNDINGBOX 8 4 0 0"
          , "STARTPROPERTIES 2", "FONT_ASCENT 4", "FONT_DESCENT 0", "ENDPROPERTIES"
          , "CHARS 1", "STARTCHAR A", "ENCODING 65", "SWIDTH 500 0", "DWIDTH 9 0"
          , "BBX 8 4 0 0", "BITMAP", "FF", "FF", "FF", "FF", "ENDCHAR", "ENDFONT", "" ])
        val cfg = { width = 100, height = 40, font = wide, theme = theme }
        val { image, ... } = Ui.render cfg Ui.init noInput
                               (column [ Ui.Button { id = "b", label = "AA" } ])
        fun red p = Word8.toString (#r (Image.getPixel image p))
      in
        (* face 2*9*2 + 4*8 = 68 px wide and 4*2 + 12 = 20 px high; text from (16, 6) *)
        checkString "metrics and glyphs come from the font" ("73 73 21 21 CC 21",
          String.concatWith " " (map red [(68, 10), (30, 20), (16, 6), (31, 13), (32, 10), (34, 10)]))
      end;
      checkString "UiRaster rejects a command it cannot draw" ("Unsupported",
        (UiRaster.toImage { width = 4, height = 4, background = #bg theme, font = font }
           [ Canvas2d.Fill { path = [], color = #fg theme } ]; "ok") handle e => exnName e)
    end
end
