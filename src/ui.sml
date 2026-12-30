(* ui.sml  -  the sml-ui engine.

   `structure Ui :> UI` re-exports the concrete types from `Prim` (opaquely) and
   adds the two pure frame functions.  The engine is one mutually-recursive pass
   because CONTAINERS (`Panel`, and later `Tabs`/`Scroll`/`Modal`) lay out and
   draw arbitrary child widgets; LEAF widgets live in their own `w_*.sml`
   modules and never recurse.  Container geometry is delegated to `sml-layout`
   via `Prim.panelRects`; everything is described by a `sml-canvas2d` scene.

   Each frame runs the pass twice.  The first run gets no input and finds where
   the open popups, open modals and text fields are.  From that the engine works
   out which layer is live, which points are covered, and where focus and typed
   text go; the second run is the real one. *)

structure Ui :> UI =
struct
  open Prim

  fun rootRect (cfg : config) : rect =
    { x = 0.0, y = 0.0, w = real (#width cfg), h = real (#height cfg) }

  (* What the first run finds in one layer (the base tree, or the content of an
     open modal), in drawing order: the area of each open popup, and each text
     field with the part of it that is not scrolled away. *)
  type layer = { popups : (string * rect) list, fields : (string * rect) list }
  val noLayer : layer = { popups = [], fields = [] }

  (* Internal render result: leaf `viewout` plus the commands drawn AFTER the
     whole tree - open popups first, then open modals above them - and the
     layers found: this one, and those of the open modals inside it. *)
  type vout = { cmds : C.cmd list, popups : C.cmd list, modals : C.cmd list
              , events : event list, state : state
              , layer : layer, modalLayers : ((string * rect) * layer) list }
  fun result (cmds, events, state) : vout =
    { cmds = cmds, popups = [], modals = [], events = events, state = state
    , layer = noLayer, modalLayers = [] }
  fun leaf ({ cmds, events, state } : viewout) : vout = result (cmds, events, state)

  (* `a` then `b`, where `b` was viewed with the state `a` returned *)
  fun join (a : vout, b : vout) : vout =
    { cmds = #cmds a @ #cmds b, popups = #popups a @ #popups b
    , modals = #modals a @ #modals b, events = #events a @ #events b
    , state = #state b
    , layer = { popups = #popups (#layer a) @ #popups (#layer b)
              , fields = #fields (#layer a) @ #fields (#layer b) }
    , modalLayers = #modalLayers a @ #modalLayers b }

  (* The frame-wide facts the second run works with: the whole input, the open
     popups of the live layer, and the open modal on top, if any. *)
  type context = { input : winput, popups : (string * rect) list
                 , top : (string * rect) option }
  val noContext : context = { input = idle, popups = [], top = NONE }

  fun sameRect (a : rect, b : rect) =
    Real.== (#x a, #x b) andalso Real.== (#y a, #y b)
    andalso Real.== (#w a, #w b) andalso Real.== (#h a, #h b)
  fun same ((i : string, a), (j, b)) = i = j andalso sameRect (a, b)

  fun outside (popups : (string * rect) list) p =
    not (List.exists (fn (_, r) => ptIn r p) popups)

  (* The input a popup sees: `over`, minus what the popups above it cover. *)
  fun popupInput (ctx : context) over self =
    let fun above [] = []
          | above (p :: ps) = if same (p, self) then ps else above ps
    in mask (outside (above (#popups ctx))) over end

  fun intersect (a : rect, b : rect) : rect =
    let val x0 = Real.max (#x a, #x b) and y0 = Real.max (#y a, #y b)
        val x1 = Real.min (#x a + #w a, #x b + #w b)
        val y1 = Real.min (#y a + #h a, #y b + #h b)
    in { x = x0, y = y0, w = Real.max (0.0, x1 - x0), h = Real.max (0.0, y1 - y0) } end

  fun maxW f xs = foldl (fn (x, a) => Real.max (a, f x)) 0.0 xs

  (* Intrinsic size of a widget (containers measure their children). *)
  fun measure (cfg : config) (w : widget) : size =
    let val pad = #pad (#theme cfg) val rh = rowH cfg in
    case w of
      Label s => WLabel.measure cfg s
    | Button r => WButton.measure cfg r
    | Checkbox r => WCheckbox.measure cfg r
    | Slider r => WSlider.measure cfg r
    | TextField r => WTextField.measure cfg r
    | Radio r => WRadio.measure cfg r
    | Dropdown { options, ... } =>
        { w = maxW (textW cfg) options + 2.0 * pad + textH cfg + 12.0, h = rh }
    | Tabs { labels, active, pages, ... } =>
        let
          val stripW = foldl (fn (l, a) => a + textW cfg l + 2.0 * pad) 0.0 labels
          val pg = if active >= 0 andalso active < length pages
                   then measure cfg (List.nth (pages, active))
                   else { w = 0.0, h = 0.0 }
        in { w = Real.max (stripW, #w pg), h = rh + #h pg } end
    | Scroll { height, child, ... } =>
        { w = #w (measure cfg child), h = height }
    | MenuBar { menus, ... } =>
        { w = foldl (fn ((t, _), a) => a + textW cfg t + 2.0 * pad) 0.0 menus, h = rh }
    | Modal { child, ... } => measure cfg child
    | Panel { dir, gap, children } =>
        let
          val sizes = map (measure cfg) children
          val n = length children
          val gaps = if n > 0 then gap * real (n - 1) else 0.0
          fun main s = if dir = L.Row then #w s else #h s
          fun cross s = if dir = L.Row then #h s else #w s
          val sumMain = foldl (fn (s, a) => a + main s) 0.0 sizes + gaps
          val maxCross = foldl (fn (s, a) => Real.max (a, cross s)) 0.0 sizes
        in
          if dir = L.Row then { w = sumMain, h = maxCross }
          else { w = maxCross, h = sumMain }
        end
    end

  (* Left-to-right tab strip rects for a Tabs widget. *)
  fun tabRects (cfg, rc : rect, labels) : rect list =
    let val pad = #pad (#theme cfg) val sh = rowH cfg
        fun go (_, []) = []
          | go (x, l :: ls) =
              let val tw = textW cfg l + 2.0 * pad
              in { x = x, y = #y rc, w = tw, h = sh } :: go (x + tw, ls) end
    in go (#x rc, labels) end

  (* Where the items of an open menu go: the popup area and each item's rect. *)
  fun menuRects (cfg, title : rect, items) =
    let
      val pad = #pad (#theme cfg) val rh = rowH cfg
      val w = Real.max (Real.max (#w title, 80.0), maxW (textW cfg) items + 2.0 * pad)
      fun item j = { x = #x title, y = #y title + rh * real (j + 1), w = w, h = rh }
    in
      ( { x = #x title, y = #y title + rh, w = w, h = rh * real (length items) }
      , List.tabulate (length items, item) )
    end

  (* Draw + interact with a widget inside `rc`, threading retained state.

     `inp` is the input this subtree receives: nothing in a dead layer (the base
     tree while a Modal is open), and never a point that a popup covers or that
     a Scroll hides.  `over` is the input for popups opened in this subtree,
     which float above both. *)
  fun view (ctx : context) (cfg : config, st : state, inp : winput, over : winput, rc : rect)
           (w : widget) : vout =
    let
      val pad = #pad (#theme cfg) val rh = rowH cfg
    in
    case w of
      Label s => leaf (WLabel.view (cfg, st, inp, rc) s)
    | Button r => leaf (WButton.view (cfg, st, inp, rc) r)
    | Checkbox r => leaf (WCheckbox.view (cfg, st, inp, rc) r)
    | Slider r => leaf (WSlider.view (cfg, st, inp, rc) r)
    | TextField r =>
        let val { cmds, events, state } = WTextField.view (cfg, st, inp, rc) r
        in { cmds = cmds, popups = [], modals = [], events = events, state = state
           , layer = { popups = [], fields = [ (#id r, rc) ] }, modalLayers = [] } end
    | Radio r => leaf (WRadio.view (cfg, st, inp, rc) r)
    | Dropdown { id, options, selected, open_ } =>
        let
          val selText = if selected >= 0 andalso selected < length options
                        then List.nth (options, selected) else ""
          val box =
            fillRect (rc, gray 0.99)
            :: strokeRect (rc, gray 0.45, 1.0)
            @ [ textIn (cfg, rc, pad, selText, #fg (#theme cfg))
            , textIn (cfg, rc, #w rc - pad - textW cfg "V", "V", #fg (#theme cfg)) ]
          fun optRect j =
            { x = #x rc, y = #y rc + rh * real (j + 1), w = #w rc, h = rh }
          val idxs = List.tabulate (length options, fn j => j)
          fun optCmds j =
            let val r = optRect j
                val face = if j = selected then #accent (#theme cfg) else gray 0.97
                val fg = if j = selected then gray 0.99 else #fg (#theme cfg)
            in fillRect (r, face) :: strokeRect (r, gray 0.55, 1.0)
               @ [ textIn (cfg, r, pad, List.nth (options, j), fg) ] end
          val pop = if open_ then List.concat (map optCmds idxs) else []
          val area = { x = #x rc, y = #y rc + rh, w = #w rc
                     , h = rh * real (length options) }
          val popInp = popupInput ctx over (id, area)
          val optClick = if open_
                         then List.find (fn j => clicked popInp (optRect j)) idxs
                         else NONE
          val events =
            case optClick of
              SOME j => [ { id = id, kind = "select", value = Int.toString j } ]
            | NONE => if clicked inp rc
                      then [ { id = id, kind = if open_ then "close" else "open"
                             , value = "" } ]
                      else []
        in { cmds = box, popups = pop, modals = [], events = events, state = st
           , layer = { popups = if open_ then [ (id, area) ] else [], fields = [] }
           , modalLayers = [] } end
    | Tabs { id, labels, active, pages } =>
        let
          val rects = tabRects (cfg, rc, labels)
          val idxs = List.tabulate (length labels, fn i => i)
          fun tabCmds i =
            let val r = List.nth (rects, i)
                val face = if i = active then gray 0.99 else gray 0.82
            in fillRect (r, face) :: strokeRect (r, gray 0.45, 1.0)
               @ [ textIn (cfg, r, pad, List.nth (labels, i), #fg (#theme cfg)) ] end
          val strip = List.concat (map tabCmds idxs)
          val tabClick = List.find (fn i => clicked inp (List.nth (rects, i))) idxs
          val tabEv = case tabClick of
                        SOME i => [ { id = id, kind = "tab", value = Int.toString i } ]
                      | NONE => []
          val pageRect = { x = #x rc, y = #y rc + rh, w = #w rc, h = #h rc - rh }
          val tabStrip = result (strip, tabEv, st)
        in
          if active >= 0 andalso active < length pages
          then join (tabStrip, view ctx (cfg, st, inp, over, pageRect)
                                    (List.nth (pages, active)))
          else tabStrip
        end
    | Scroll { id, height, child } =>
        let
          val vp = { x = #x rc, y = #y rc, w = #w rc, h = height }
          val cs = measure cfg child
          val maxOff = Real.max (0.0, #h cs - height)
          val off = clampr (0.0, maxOff) (scrollOf st id)
          val childRect = { x = #x rc, y = #y rc - off, w = #w rc, h = #h cs }
          val cv = view ctx (cfg, st, mask (ptIn vp) inp, over, childRect) child
          (* scrollbar on the right edge (drawn outside the clip, always visible) *)
          val barW = 6.0
          val barX = #x rc + #w rc - barW
          val track = { x = barX, y = #y rc, w = barW, h = height }
          val thumbH = if #h cs <= 0.0 then height
                       else Real.min (height, Real.max (12.0, height * height / #h cs))
          val thumbY = if maxOff <= 0.0 then #y rc
                       else #y rc + (height - thumbH) * (off / maxOff)
          val thumb = { x = barX, y = thumbY, w = barW, h = thumbH }
          val clipped = [ C.Save, clipRect vp ] @ #cmds cv @ [ C.Restore ]
          val chrome = fillRect (track, gray 0.85) :: fillRect (thumb, gray 0.55)
                       :: strokeRect (vp, gray 0.45, 1.0)
          val { popups, fields } = #layer cv
        in { cmds = clipped @ chrome, popups = #popups cv, modals = #modals cv
           , events = #events cv, state = #state cv
           , layer = { popups = popups
                     , fields = map (fn (f, r) => (f, intersect (vp, r))) fields }
           , modalLayers = #modalLayers cv } end
    | Panel { dir, gap, children } =>
        let
          val sizes = map (measure cfg) children
          val rects = panelRects (dir, gap, sizes, rc)
          fun add (c, r, acc) = join (acc, view ctx (cfg, #state acc, inp, over, r) c)
        in ListPair.foldl add (result ([], [], st)) (children, rects) end
    | MenuBar { id, menus } =>
        let
          val titles = map #1 menus
          val rects = tabRects (cfg, rc, titles)
          val idxs = List.tabulate (length titles, fn i => i)
          (* the open menu, if it is one of this bar's *)
          val openI =
            case #menu st of
              NONE => NONE
            | SOME { bar, index, title } =>
                if bar = id then List.find (fn i => i = index
                                              andalso List.nth (titles, i) = title) idxs
                else NONE
          fun titleCmds i =
            let val r = List.nth (rects, i) val t = List.nth (titles, i)
                val hot = (openI = SOME i)
                val face = if hot then #accent (#theme cfg) else gray 0.88
                val fg = if hot then gray 0.99 else #fg (#theme cfg)
            in [ fillRect (r, face), textIn (cfg, r, pad, t, fg) ] end
          val cmds = fillRect (rc, gray 0.88) :: List.concat (map titleCmds idxs)
          (* a click on a title opens its menu, or closes it if it is open *)
          fun clickTitle () =
            case List.find (fn i => clicked inp (List.nth (rects, i))) idxs of
              NONE => st
            | SOME i =>
                setMenu st (if openI = SOME i then NONE
                            else SOME { bar = id, index = i, title = List.nth (titles, i) })
        in
          case openI of
            NONE => result (cmds, [], clickTitle ())
          | SOME i0 =>
              let
                val items = #2 (List.nth (menus, i0))
                val (area, itemRects) = menuRects (cfg, List.nth (rects, i0), items)
                val popInp = popupInput ctx over (id, area)
                val rows = ListPair.zip (items, itemRects)
                val pop = List.concat (map (fn (item, r) =>
                    fillRect (r, gray 0.97) :: strokeRect (r, gray 0.55, 1.0)
                    @ [ textIn (cfg, r, pad, item, #fg (#theme cfg)) ]) rows)
                val (events, state) =
                  case List.find (fn (_, r) => clicked popInp r) rows of
                    SOME (item, _) =>
                      ([ { id = id, kind = "menu", value = item } ], setMenu st NONE)
                  | NONE => ([], clickTitle ())
              in { cmds = cmds, popups = pop, modals = [], events = events, state = state
                 , layer = { popups = [ (id, area) ], fields = [] }, modalLayers = [] } end
        end
    | Modal { id, title, open_, child } =>
        (* closed, it shows its child in place: a host can wrap its whole page in one *)
        if not open_ then view ctx (cfg, st, inp, over, rc) child
        else
          let
            val ww = real (#width cfg) and hh = real (#height cfg)
            val cs = measure cfg child
            val cp = pad val titleH = rh
            val winW = Real.max (#w cs + 2.0 * cp, 160.0)
            val winH = titleH + #h cs + 2.0 * cp
            val winX = (ww - winW) / 2.0 and winY = (hh - winH) / 2.0
            val winRect = { x = winX, y = winY, w = winW, h = winH }
            val titleRect = { x = winX, y = winY, w = winW, h = titleH }
            val closeRect = { x = winX + winW - titleH, y = winY, w = titleH, h = titleH }
            val contentRect = { x = winX + cp, y = winY + titleH + cp
                              , w = #w cs, h = #h cs }
            (* only the modal on top is live; its own popups cover it too *)
            val self = (id, winRect)
            val over = case #top ctx of
                         SOME t => if same (t, self) then #input ctx else idle
                       | NONE => idle
            val inp = mask (outside (#popups ctx)) over
            val cv = view ctx (cfg, st, inp, over, contentRect) child
            val backdrop = fillRect ({ x = 0.0, y = 0.0, w = ww, h = hh }, gray 0.30)
            val chrome =
              fillRect (winRect, gray 0.95)
              :: strokeRect (winRect, gray 0.40, 1.0)
              @ [ fillRect (titleRect, #accent (#theme cfg))
                , textIn (cfg, titleRect, cp, title, gray 0.99)
                , fillRect (closeRect, gray 0.85)
                , textIn (cfg, closeRect, (titleH - textW cfg "X") / 2.0, "X", #fg (#theme cfg)) ]
            val closeEv = if clicked inp closeRect
                          then [ { id = id, kind = "close", value = "" } ] else []
          in { cmds = [], popups = []
             , modals = backdrop :: chrome @ #cmds cv @ #popups cv @ #modals cv
             , events = closeEv @ #events cv, state = #state cv
             , layer = noLayer
             , modalLayers = (self, #layer cv) :: #modalLayers cv } end
    end

  (* Advance focus to the id after the current focus (cycling); if nothing is
     focused, focus the first; if the focused id is last/unknown, wrap. *)
  fun nextFocus (focus, ids : string list) =
    case ids of
      [] => focus
    | first :: _ =>
        let
          fun nextAfter (_, []) = first
            | nextAfter (cur, x :: rest) =
                if x = cur then (case rest of y :: _ => y | [] => first)
                else nextAfter (cur, rest)
        in SOME (case focus of SOME f => nextAfter (f, ids) | NONE => first) end

  (* Replay this frame's input in order against the live layer.  A click on a
     text field and FocusNext move the focus, and characters go to the field
     that has it at that moment. *)
  fun replay (st : state, { mouse_x, mouse_y, mouse_down, keys } : frameinput, layer : layer) =
    let
      val { popups, fields } = layer
      val ids = map #1 fields
      fun fieldAt (d, u) =
        if outside popups d andalso outside popups u
        then List.find (fn (_, r) => ptIn r d andalso ptIn r u) fields
        else NONE
      fun step (key, acc as { focus, press, clicks, typed }) =
        case key of
          Mouse (Down p) => { focus = focus, press = SOME p, clicks = clicks, typed = typed }
        | Mouse (Up p) =>
            (* a host that never reports the press gets a click where it released *)
            let val d = getOpt (press, p)
            in { focus = case fieldAt (d, p) of SOME (id, _) => SOME id | NONE => focus
               , press = NONE, clicks = (d, p) :: clicks, typed = typed } end
        | FocusNext =>
            { focus = nextFocus (focus, ids), press = press, clicks = clicks, typed = typed }
        | Char c =>
            (case focus of
               SOME f =>
                 if c <> "" andalso List.exists (fn id => id = f) ids
                 then { focus = focus, press = press, clicks = clicks
                      , typed = upsert (typed, f, getOpt (assoc (typed, f), "") ^ c) }
                 else acc
             | NONE => acc)
        | _ => acc
      val { focus, press, clicks, typed } =
        foldl step { focus = focusOf st, press = #press st, clicks = [], typed = [] } keys
      val clicks = rev clicks
      val pointer = (mouse_x, mouse_y)
      (* a host may report the button only through `mouse_down`; then every
         frame is a press at the pointer, and none is remembered *)
      val held = if mouse_down then SOME (getOpt (press, pointer)) else NONE
      val input : winput =
        { hover = SOME pointer, held = held, clicks = clicks
        , drags = clicks @ (case held of SOME d => [ (d, pointer) ] | NONE => [])
        , typed = typed }
    in (setPress (setFocus st focus) press, input) end

  fun frame (cfg : config) (st : state) (input : frameinput) (w : widget) =
    let
      val root = rootRect cfg
      val found = view noContext (cfg, st, idle, idle, root) w
      (* the last open modal is on top and takes all input *)
      val (top, layer) =
        case rev (#modalLayers found) of
          (m, layer) :: _ => (SOME m, layer)
        | [] => (NONE, #layer found)
      val (st, input) = replay (st, input, layer)
      val ctx : context = { input = input, popups = #popups layer, top = top }
      val over = if Option.isSome top then idle else input
      val { cmds, popups, modals, events, state, ... } =
        view ctx (cfg, st, mask (outside (#popups layer)) over, over, root) w
      val scene : C.scene = fillRect (root, #bg (#theme cfg)) :: (cmds @ popups @ modals)
    in { state = state, events = events, scene = scene } end

  fun render (cfg : config) (st : state) (input : frameinput) (w : widget) =
    let
      val { state, events, scene } = frame cfg st input w
      val image =
        UiRaster.toImage { width = #width cfg, height = #height cfg
                         , background = #bg (#theme cfg), font = #font cfg } scene
    in { state = state, image = image, events = events } end
end
