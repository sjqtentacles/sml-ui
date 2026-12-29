(* test_dropdown.sml  -  Dropdown closed/open golden frames, open/close, and
   option selection from the popup overlay. *)

structure DropdownTests =
struct
  open Support

  fun dd open_ =
    Ui.Panel { dir = Layout.Column, gap = 6.0
             , children = [ Ui.Dropdown { id = "dd", options = ["A", "B", "C"]
                                        , selected = 0, open_ = open_ } ] }

  (* box row 0..26; popup opt0 26..52, opt1 52..78, opt2 78..104 *)
  fun run () =
    let
      val csClosed = shot (200, 140) Ui.init noInput (dd false)
      val csOpen   = shot (200, 140) Ui.init noInput (dd true)
      val { events = evOpen, ... }  = frameOf (200, 140) Ui.init (click (20, 12)) (dd false)
      val { events = evClose, ... } = frameOf (200, 140) Ui.init (click (20, 12)) (dd true)
      val { events = evSel, ... }   = frameOf (200, 140) Ui.init (click (20, 65)) (dd true)
    in
      section "dropdown";
      checkString "dropdown closed golden" ("545458F8", csClosed);
      checkString "dropdown open golden"   ("EF7F0CE5", csOpen);
      checkBool   "open differs from closed" (true, csClosed <> csOpen);
      checkString "click closed box opens"  ("dd:open=",  eventsStr evOpen);
      checkString "click open box closes"   ("dd:close=", eventsStr evClose);
      checkString "click popup option selects" ("dd:select=1", eventsStr evSel);

      (* an open popup covers what lies under it *)
      let
        val popup = Ui.Dropdown { id = "dd", options = ["A", "B", "C"]
                                , selected = 0, open_ = true }
        val overButton = column [ popup, Ui.Button { id = "ok", label = "OK" } ]
        val overField = column [ popup, Ui.TextField { id = "tf", value = "" } ]
        (* the second box is at y 32; its popup, from y 58, is above the first one *)
        val twoOpen = column [ popup, Ui.Dropdown { id = "d2", options = ["X", "Y"]
                                                  , selected = 0, open_ = true } ]
        fun at p widget = frameOf (200, 140) Ui.init (click p) widget
      in
        checkString "popup click does not reach the button" ("dd:select=0",
          eventsStr (#events (at (20, 40) overButton)));
        checkString "popup click does not move focus" ("<none>",
          focusName (#state (at (20, 40) overField)));
        checkString "only the popup on top is clicked" ("d2:select=0",
          eventsStr (#events (at (20, 65) twoOpen)));
        checkString "a popup may leave its scroll viewport" ("dd:select=1",
          eventsStr (#events (at (20, 65) (Ui.Scroll { id = "s", height = 30.0, child = popup }))))
      end
    end
end
