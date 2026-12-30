(* test_modal.sml  -  Modal renders centered window chrome over a dimmed
   backdrop, fires a close event from its title-bar X, and TRAPS clicks so
   widgets beneath an open modal do not react. *)

structure ModalTests =
struct
  open Support

  val body = Ui.Panel { dir = Layout.Column, gap = 6.0
                      , children = [ Ui.Label "BODY", Ui.Button { id = "okb", label = "OK" } ] }
  fun modal open_ = Ui.Modal { id = "m", title = "HELLO", open_ = open_, child = body }

  (* a base button behind a (possibly open) modal, to prove click-trapping *)
  fun behind open_ =
    Ui.Panel { dir = Layout.Column, gap = 6.0
             , children = [ Ui.Button { id = "bg", label = "BG" }
                          , Ui.Modal { id = "m2", title = "T", open_ = open_
                                     , child = Ui.Label "X" } ] }

  (* window centers at winX=40, winY=40, winW=160, winH=100;
     close box x 174..200, y 40..66 *)
  fun run () =
    let
      val csClosed = shot (240, 180) Ui.init noInput (modal false)
      val csOpen   = shot (240, 180) Ui.init noInput (modal true)
      val { events = evClose, ... } = frameOf (240, 180) Ui.init (click (185, 52)) (modal true)
      val { events = evTrapped, ... } = frameOf (240, 180) Ui.init (click (10, 12)) (behind true)
      val { events = evLive, ... }    = frameOf (240, 180) Ui.init (click (10, 12)) (behind false)
    in
      section "modal";
      checkString "modal closed golden" ("6CF46278", csClosed);
      checkString "modal open golden"   ("E7B971CE", csOpen);
      checkBool   "open differs from closed" (true, csClosed <> csOpen);
      checkString "close button fires close" ("m:close=", eventsStr evClose);
      checkInt    "open modal traps base clicks" (0, length evTrapped);
      checkString "closed modal lets base click through" ("bg:click=", eventsStr evLive);

      let
        fun drop open_ = Ui.Dropdown { id = "d", options = ["A"], selected = ~1, open_ = open_ }
        fun box (id, title, child) = Ui.Modal { id = id, title = title, open_ = true, child = child }
        val under = column [ modal true, drop true ]
        val inside = box ("m", "T", column [ drop true, Ui.Button { id = "ok", label = "OK" } ])
        val stacked = column [ box ("m1", "ONE", Ui.Button { id = "b1", label = "OK" })
                             , box ("m2", "TWO", Ui.Button { id = "b2", label = "OK" }) ]
        fun clickAt p widget = eventsStr (#events (frameOf (240, 180) Ui.init (click p) widget))
      in
        (* the option row "A" comes before the dialog, so the backdrop hides it *)
        checkString "popup under an open modal is drawn below it"
          ("@70 V@70 A@96 HELLO@46 X@46 BODY@80 OK@112", textsOf (240, 180) Ui.init under);
        (* the window is 160 x 94 at (40, 43); its content starts at (48, 77), so the
           option row is at y 103 to 129 and the button at y 109 *)
        checkString "popup inside a modal covers its button" ("d:select=0", clickAt (60, 115) inside);
        checkString "only the modal on top takes clicks" ("b2:click=", clickAt (60, 100) stacked)
      end
    end
end
