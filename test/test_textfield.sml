(* test_textfield.sml  -  TextField focus, typing into the retained buffer, and
   deterministic FocusNext cycling between two fields. *)

structure TextFieldTests =
struct
  open Support

  val one = Ui.Panel { dir = Layout.Column, gap = 6.0
                     , children = [ Ui.TextField { id = "tf", value = "HI" } ] }
  val two = Ui.Panel { dir = Layout.Column, gap = 6.0
                     , children = [ Ui.TextField { id = "tf1", value = "" }
                                  , Ui.TextField { id = "tf2", value = "" } ] }

  fun run () =
    let
      val csIdle = shot (220, 60) Ui.init noInput one
      (* focus by click, then type 'A' into the buffer *)
      val { state = st1, ... } = frameOf (220, 60) Ui.init (click (20, 12)) one
      val csFocused = shot (220, 60) st1 noInput one
      val { state = st2, events = evType, ... } = frameOf (220, 60) st1 (chars ["A"]) one

      (* FocusNext moves from tf1 to tf2 *)
      val stFocus1 = Ui.setFocus Ui.init (SOME "tf1")
      val { state = stNext, ... } = frameOf (240, 90) stFocus1 focusNext two
    in
      section "textfield";
      checkString "textfield idle golden"   ("DAE04CAC", csIdle);
      checkBool   "click sets focus" (true, Ui.focusOf st1 = SOME "tf");
      checkBool   "focused frame differs"   (true, csIdle <> csFocused);
      checkString "typing appends to buffer" ("tf:input=HIA", eventsStr evType);
      checkString "buffer retained in state" ("HIA",
        case Ui.textOf st2 "tf" of SOME s => s | NONE => "<none>");
      checkBool   "FocusNext tf1 -> tf2" (true, Ui.focusOf stNext = SOME "tf2");

      (* focus and typing in one frame are taken in input order *)
      let
        fun run1 keys pos = frameOf (240, 90) stFocus1 (input keys pos false) two
        val clickThenType = run1 [down (20, 45), up (20, 45), Ui.Char "A"] (20, 45)
        val mixed = run1 [Ui.Char "a", Ui.FocusNext, Ui.Char "b", Ui.Char "c"] (~1, ~1)
      in
        checkString "text goes only to the newly focused field" ("tf2:input=A",
          eventsStr (#events clickThenType));
        checkString "FocusNext between characters" ("tf1:input=a;tf2:input=bc",
          eventsStr (#events mixed))
      end;
      let
        fun tf id = Ui.TextField { id = id, value = "" }
        fun focusAfter keys widget from =
          focusName (#state (frameOf (240, 180) (Ui.setFocus Ui.init (SOME from))
                                     (input keys (~1, ~1) false) widget))
        val abc = column [ tf "a", tf "b", tf "c" ]
        val tabs = Ui.Tabs { id = "t", labels = ["P", "Q"], active = 0
                           , pages = [ tf "a", tf "b" ] }
        fun modal open_ = Ui.Modal { id = "m", title = "T", open_ = open_
                                   , child = column [ tf "in1", tf "in2" ] }
      in
        checkString "FocusNext twice moves two fields" ("c",
          focusAfter [Ui.FocusNext, Ui.FocusNext] abc "a");
        checkString "FocusNext wraps" ("a", focusAfter [Ui.FocusNext] abc "c");
        checkString "FocusNext skips an inactive tab page" ("a",
          focusAfter [Ui.FocusNext] tabs "a");
        checkString "FocusNext stays inside an open modal" ("in1",
          focusAfter [Ui.FocusNext] (column [ tf "a", modal true ]) "in2");
        checkString "FocusNext leaves fields under an open modal" ("in1",
          focusAfter [Ui.FocusNext] (column [ tf "a", modal true ]) "a");
        checkString "FocusNext reaches the child of a closed modal" ("in1",
          focusAfter [Ui.FocusNext] (column [ tf "a", modal false ]) "a")
      end;

      (* text longer than the 180 px box, with the border's last pixel at x 180 *)
      let
        val long = Ui.Panel { dir = Layout.Row, gap = 0.0, children =
          [ Ui.TextField { id = "tf", value = CharVector.tabulate (30, fn _ => #"A") } ] }
      in
        checkInt "long text stays in the box" (0, inked (400, 40) Ui.init long (181, 0, 400, 40));
        checkInt "long text stays in the box when focused" (0,
          inked (400, 40) (Ui.setFocus Ui.init (SOME "tf")) long (181, 0, 400, 40))
      end;
      checkString "focused border is 2 px wide" ("33 33 FC FC 33 33",
        reds (220, 60) (Ui.setFocus Ui.init (SOME "tf")) one
             [(0, 13), (1, 13), (2, 13), (178, 13), (179, 13), (180, 13)])
    end
end
