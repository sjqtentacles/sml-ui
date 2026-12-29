(* test_menubar.sml  -  MenuBar opens a menu on a title click and fires a
   {kind="menu"} event on item selection; open menu is an overlay. *)

structure MenuBarTests =
struct
  open Support

  val mb = Ui.MenuBar { id = "mb"
                      , menus = [ ("FILE", ["OPEN", "SAVE", "QUIT"])
                                , ("EDIT", ["COPY", "PASTE"]) ] }
  val w = Ui.Panel { dir = Layout.Column, gap = 6.0, children = [ mb ] }

  (* titles: FILE x 0..64, EDIT x 64..128 (bar height 26).
     FILE's items popup: OPEN 26..52, SAVE 52..78, QUIT 78..104 *)
  fun run () =
    let
      val csClosed = shot (240, 140) Ui.init noInput w
      (* click FILE to open the menu (engine records it in state) *)
      val { state = st1, ... } = frameOf (240, 140) Ui.init (click (20, 12)) w
      val csOpen = shot (240, 140) st1 noInput w
      (* with FILE open, click SAVE item *)
      val { events = evSave, state = st2, ... } =
        frameOf (240, 140) st1 (click (20, 65)) w
      (* clicking FILE again closes it *)
      val { state = st3, ... } = frameOf (240, 140) st1 (click (20, 12)) w
    in
      section "menubar";
      checkString "menubar closed golden" ("3D4D89E1", csClosed);
      checkString "menubar open golden"   ("9F5B383D", csOpen);
      checkBool   "open differs from closed" (true, csClosed <> csOpen);
      checkBool   "title click opens menu" (true, Ui.menuOf st1 = SOME "FILE");
      checkString "item click fires menu event" ("mb:menu=SAVE", eventsStr evSave);
      checkBool   "item click closes menu" (true, Ui.menuOf st2 = NONE);
      checkBool   "re-click title closes menu" (true, Ui.menuOf st3 = NONE);

      let
        val { events, state, ... } =
          frameOf (240, 140) st1 (click (20, 40)) (column [ mb, Ui.Button { id = "ok", label = "OK" } ])
      in
        checkString "item click does not reach a button below" ("mb:menu=OPEN", eventsStr events);
        checkBool   "and closes the menu" (true, Ui.menuOf state = NONE)
      end;
      (* two bars with the same title: bar 1 at y 0, bar 2 at y 32 *)
      let
        fun bar (id, item) = Ui.MenuBar { id = id, menus = [ ("FILE", [item]) ] }
        val bars = column [ bar ("mb1", "NEW"), bar ("mb2", "OPEN") ]
        fun after p st = #state (frameOf (240, 140) st (click p) bars)
        val open1 = after (20, 12) Ui.init
        val open2 = after (20, 55) open1
      in
        checkString "only the clicked bar opens" ("FILE@6 FILE@38 NEW@32", textsOf (240, 140) open1 bars);
        checkString "clicking the other bar switches" ("FILE@6 FILE@38 OPEN@64", textsOf (240, 140) open2 bars);
        checkBool   "menuOf still gives the title" (true, Ui.menuOf open2 = SOME "FILE")
      end;
      (* 10 characters at scale 2 and 8 px of padding on each side: 136 px *)
      let
        val wide = column [ Ui.MenuBar { id = "mb", menus = [ ("FILE", ["SAVE AS..."]) ] } ]
        val { state, ... } = frameOf (240, 140) Ui.init (click (20, 12)) wide
        val { events, ... } = frameOf (240, 140) state (click (130, 40)) wide
      in
        checkString "popup is as wide as its longest item" ("8C EB",
          reds (240, 140) state wide [(136, 40), (137, 40)]);
        checkString "and can be clicked there" ("mb:menu=SAVE AS...", eventsStr events)
      end
    end
end
