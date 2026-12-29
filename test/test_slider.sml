(* test_slider.sml  -  Slider golden frame + exact value mapping from mouse-x. *)

structure SliderTests =
struct
  open Support

  val w = Ui.Panel { dir = Layout.Column, gap = 6.0
                   , children = [ Ui.Slider { id = "s", lo = 0.0, hi = 100.0, value = 25.0 } ] }

  (* track geometry: thumbR = textH(scale 2)/2 = 7 ; trackX = 7 ; trackW = 160-14 = 146 *)
  fun run () =
    let
      val csMid = shot (200, 80) Ui.init noInput w
      val { events = evHalf, ... } = frameOf (200, 80) Ui.init (click (80, 13)) w  (* (80-7)/146 = 0.5 *)
      val { events = evLo, ... }   = frameOf (200, 80) Ui.init (click (7, 13)) w   (* frac 0 *)
      val { events = evHi, ... }   = frameOf (200, 80) Ui.init (click (153, 13)) w (* frac 1 *)
    in
      section "slider";
      checkString "slider golden" ("E21D4BD6", csMid);
      checkString "mouse mid -> 50.00"  ("s:change=50.00",  eventsStr evHalf);
      checkString "mouse left -> 0.00"  ("s:change=0.00",   eventsStr evLo);
      checkString "mouse right -> 100.00" ("s:change=100.00", eventsStr evHi);

      (* a drag goes on outside the row, and only a press on the row starts one *)
      let
        val { state = st1, events = e1, ... } = frameOf (200, 80) Ui.init (press (80, 13)) w
        val { state = st2, events = e2, ... } =
          frameOf (200, 80) st1 (input [Ui.Mouse (Ui.Move (153.0, 60.0))] (153, 60) true) w
        val { state = st3, events = e3, ... } =
          frameOf (200, 80) st2 (input [up (7, 70)] (7, 70) false) w
        val { events = e4, ... } = frameOf (200, 80) st3 (hover (80, 13)) w
        val { state = st5, ... } = frameOf (200, 80) Ui.init (press (80, 70)) w
        val { events = e6, ... } = frameOf (200, 80) st5 (input [] (80, 13) true) w
      in
        checkString "drag follows the pointer outside the row"
          ("s:change=50.00|s:change=100.00|s:change=0.00|",
           String.concatWith "|" (map eventsStr [e1, e2, e3, e4]));
        checkString "a press elsewhere does not drag" ("", eventsStr e6)
      end;
      (* a host that sets only mouse_down, without Down and Up *)
      let
        val { state = st1, events = e1, ... } = frameOf (200, 80) Ui.init (input [] (80, 13) true) w
        val { state = st2, events = e2, ... } = frameOf (200, 80) st1 (input [] (153, 13) true) w
        val { state = st3, events = e3, ... } = frameOf (200, 80) st2 (input [] (153, 13) false) w
        val { events = e4, ... } = frameOf (200, 80) st3 (input [] (7, 13) true) w
      in
        checkString "mouse_down alone drags" ("s:change=50.00|s:change=100.00||s:change=0.00",
          String.concatWith "|" (map eventsStr [e1, e2, e3, e4]))
      end;
      let fun at v = Ui.Slider { id = "s", lo = 0.0, hi = 1.0, value = v }
          val nan = 0.0 / 0.0
      in
        checkString "NaN value renders" ("ok", renders (200, 80) Ui.init (at nan));
        checkBool   "NaN value is drawn as lo" (true,
          (shot (200, 80) Ui.init noInput (at nan) handle _ => "raised")
            = shot (200, 80) Ui.init noInput (at 0.0))
      end
    end
end
