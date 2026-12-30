(* test_button.sml  -  Button golden frames + click dispatch. *)

structure ButtonTests =
struct
  open Support

  val w = Ui.Panel { dir = Layout.Column, gap = 6.0
                   , children = [ Ui.Button { id = "ok", label = "OK" } ] }

  fun run () =
    let
      val csNormal = shot (200, 80) Ui.init noInput w
      val csPressed = shot (200, 80) Ui.init (press (20, 12)) w
      val { events = evIn, ... } = frameOf (200, 80) Ui.init (click (20, 12)) w
      val { events = evOut, ... } = frameOf (200, 80) Ui.init (click (150, 70)) w
    in
      section "button";
      checkString "button normal golden"  ("4691AA34", csNormal);
      checkString "button pressed golden"  ("A2A6EF98", csPressed);
      checkBool   "pressed differs from normal" (true, csNormal <> csPressed);
      checkString "click inside fires click" ("ok:click=", eventsStr evIn);
      checkInt    "click outside fires nothing" (0, length evOut);

      (* all four sides of the outline are drawn: left, right, top, bottom *)
      checkString "border on four sides" ("73 73 73 73",
        reds (200, 80) Ui.init w [(0, 13), (56, 13), (30, 0), (30, 26)]);

      (* a click needs the press and the release on the button *)
      checkString "press elsewhere, release on the button" ("",
        eventsStr (#events (frameOf (200, 80) Ui.init
          (input [down (150, 70), up (20, 12)] (20, 12) false) w)));
      checkString "press on the button, release elsewhere" ("",
        eventsStr (#events (frameOf (200, 80) Ui.init
          (input [down (20, 12), up (150, 70)] (150, 70) false) w)));
      let
        val { state, events = e1, ... } = frameOf (200, 80) Ui.init (press (20, 12)) w
        val { events = e2, ... } = frameOf (200, 80) state (input [up (30, 14)] (30, 14) false) w
        val { state = stOut, ... } = frameOf (200, 80) Ui.init (press (150, 70)) w
        val { events = e3, ... } = frameOf (200, 80) stOut (input [up (20, 12)] (20, 12) false) w
      in
        checkString "press and release in two frames" ("|ok:click=", eventsStr e1 ^ "|" ^ eventsStr e2);
        checkString "press elsewhere in an earlier frame" ("", eventsStr e3)
      end;
      checkString "release without a reported press still clicks" ("ok:click=",
        eventsStr (#events (frameOf (200, 80) Ui.init (input [up (20, 12)] (20, 12) false) w)));
      checkString "mouse_down alone shows the button pressed" (csPressed,
        shot (200, 80) Ui.init (input [] (20, 12) true) w);
      (* two buttons sharing the edge y = 26 *)
      checkString "a shared edge belongs to one button" ("b:click=",
        eventsStr (#events (frameOf (200, 80) Ui.init (click (20, 26))
          (Ui.Panel { dir = Layout.Column, gap = 0.0
                    , children = [ Ui.Button { id = "a", label = "OK" }
                                 , Ui.Button { id = "b", label = "OK" } ] }))))
    end
end
