(* w_textfield.sml  -  the TextField leaf widget: an editable single-line text
   field with a retained buffer and click-to-focus.

   Reference implementation for the per-widget leaf-module contract:

     measure : Prim.config -> ARGS -> Prim.size
     view    : Prim.config * Prim.state * Prim.winput * Prim.rect -> ARGS
               -> Prim.viewout

   A leaf never recurses into other widgets; it only draws itself within the
   rect the engine assigns and reports any events/state it produced.  Focus is
   the engine's job, not ours: it applies clicks, FocusNext and typed characters
   in order before any field is viewed, so `st` holds the final focus and
   `#typed input` the text that belongs to each field. *)

structure WTextField =
struct
  fun measure (cfg : Prim.config) ({ id = _, value = _ } : { id : string, value : string })
      : Prim.size =
    { w = 180.0, h = Prim.rowH cfg }

  fun view (cfg : Prim.config, st : Prim.state, input : Prim.winput, rc : Prim.rect)
           ({ id, value } : { id : string, value : string }) : Prim.viewout =
    let
      val theme = #theme cfg
      fun eff s = case Prim.textOf s id of SOME t => t | NONE => value

      (* 1. a click initializes the buffer *)
      val st2 =
        if Prim.clicked input rc andalso not (Option.isSome (Prim.textOf st id))
        then Prim.setText st id value
        else st

      (* 2. append the characters typed into this field *)
      val (st3, events) =
        case Prim.assoc (#typed input, id) of
          SOME typed =>
            let val newText = eff st2 ^ typed
            in (Prim.setText st2 id newText,
                [ { id = id, kind = "input", value = newText } ]) end
        | NONE => (st2, [])

      (* render with FINAL text + focus from st3 *)
      val txt = eff st3
      val focused = Prim.focusOf st3 = SOME id
      val face = Prim.fillRect (rc, Prim.gray 0.99)
      val border =
        if focused then Prim.strokeRect (rc, #accent theme, 2.0)
        else Prim.strokeRect (rc, Prim.gray 0.45, 1.0)
      val body = Prim.textIn (cfg, rc, #pad theme, txt, #fg theme)
      val caretCmds =
        if focused then
          let val caretX = #x rc + #pad theme + Prim.textW cfg txt
              val caret = { x = caretX
                          , y = #y rc + (#h rc - Prim.textH cfg) / 2.0
                          , w = 2.0, h = Prim.textH cfg }
          in [ Prim.fillRect (caret, #fg theme) ] end
        else []
    in
      (* text longer than the box is cut at its edge; the border goes on top *)
      { cmds = [ face, Canvas2d.Save, Prim.clipRect rc, body ] @ caretCmds
               @ [ Canvas2d.Restore ] @ border
      , events = events
      , state = st3 }
    end
end
