(* test_scroll.sml  -  Scroll clips its child to the viewport and offsets the
   content by the retained scroll position (golden at two offsets). *)

structure ScrollTests =
struct
  open Support

  val tall = Ui.Panel { dir = Layout.Column, gap = 4.0
                      , children = [ Ui.Label "ITEM ONE", Ui.Label "ITEM TWO"
                                   , Ui.Label "ITEM THREE", Ui.Label "ITEM FOUR"
                                   , Ui.Label "ITEM FIVE" ] }
  val w = Ui.Scroll { id = "sc", height = 60.0, child = tall }

  fun run () =
    let
      val csTop = shot (200, 80) Ui.init noInput w
      val st30 = Ui.setScroll Ui.init "sc" 30.0
      val csMid = shot (200, 80) st30 noInput w
    in
      section "scroll";
      checkString "scroll offset 0 golden"  ("1DE3B765", csTop);
      checkString "scroll offset 30 golden" ("0BB50225", csMid);
      checkBool   "scrolling changes the frame" (true, csTop <> csMid);

      let
        val buttons = Ui.Panel { dir = Layout.Column, gap = 4.0
                               , children = map (fn i => Ui.Button { id = i, label = i })
                                                ["b0", "b1", "b2", "b3"] }
        val sb = Ui.Scroll { id = "sb", height = 60.0, child = buttons }
        fun clicks st p = eventsStr (#events (frameOf (200, 180) st (click p) sb))
      in
        (* the viewport's own border is at y 60 *)
        checkInt "nothing is drawn below the viewport" (0,
          inked (200, 180) Ui.init sb (0, 61, 200, 180));
        checkString "a child outside the viewport gets no click" ("", clicks Ui.init (10, 100));
        checkString "a child inside the viewport does" ("b1:click=", clicks Ui.init (10, 40));
        checkString "a scrolled child is clicked where it shows" ("b3:click=",
          clicks (Ui.setScroll Ui.init "sb" 56.0) (10, 40))
      end;
      let
        fun thumbs widget =
          String.concatWith "," (List.mapPartial
            (fn Canvas2d.FillRect ({ w, h, ... }, _) =>
                  if Real.== (w, 6.0) then SOME (Int.toString (Real.floor h)) else NONE
              | _ => NONE)
            (#scene (Ui.frame (config (200, 180)) Ui.init noInput widget)))
        fun short height = Ui.Scroll { id = "s", height = height, child = Ui.Label "A" }
      in
        checkString "thumb is no longer than the track" ("60,60", thumbs (short 60.0));
        checkString "thumb of a very low viewport" ("8,8", thumbs (short 8.0));
        checkString "infinite height renders" ("ok", renders (200, 80) Ui.init (short Real.posInf));
        checkString "NaN offset renders" ("ok",
          renders (200, 80) (Ui.setScroll Ui.init "sc" (0.0 / 0.0)) w);
        checkString "coordinates past 2^31 render" ("ok",
          renders (200, 80) Ui.init
            (Ui.Panel { dir = Layout.Column, gap = 3E9
                      , children = [ Ui.Label "A", Ui.Button { id = "b", label = "B" } ] }))
      end
    end
end
