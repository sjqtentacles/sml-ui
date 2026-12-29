(* ui_raster.sml  -  rasterize a sml-ui scene with the config's bitmap font.

   `Canvas2d.toImage` draws text with a small built-in font: upper case, digits
   and a few signs, with every other character left blank.  `toImage` here takes
   the font instead and draws each glyph from it, clipped like the rects.  It
   covers the commands sml-ui emits: FillRect, Text, Save, Restore and Clip.
   Any other command raises `Unsupported`. *)

structure UiRaster :>
sig
  exception Unsupported
  val toImage : { width : int, height : int, background : Canvas2d.color
                , font : Font.font } -> Canvas2d.scene -> Image.image
end =
struct
  structure C = Canvas2d

  exception Unsupported

  (* inclusive pixel bounds *)
  type bounds = { x0 : int, y0 : int, x1 : int, y1 : int }

  fun inter (p : bounds, q : bounds) : bounds =
    { x0 = Int.max (#x0 p, #x0 q), y0 = Int.max (#y0 p, #y0 q)
    , x1 = Int.min (#x1 p, #x1 q), y1 = Int.min (#y1 p, #y1 q) }

  fun boundsOf ({ x, y, w, h } : C.rect) : bounds =
    { x0 = Prim.iround x, y0 = Prim.iround y
    , x1 = Prim.iround (x + w) - 1, y1 = Prim.iround (y + h) - 1 }

  fun toImage { width, height, background, font } scene =
    let
      val buf = Word8Array.array (4 * width * height, 0w0)
      val full : bounds = { x0 = 0, y0 = 0, x1 = width - 1, y1 = height - 1 }

      fun fill (b, color) =
        let
          val px = Color.pack color      (* 0xRRGGBBAA *)
          fun byte sh =
            Word8.fromInt (Word32.toInt (Word32.andb (Word32.>> (px, sh), 0wxFF)))
          val r = byte 0w24 and g = byte 0w16 and bl = byte 0w8 and a = byte 0w0
          fun row y =
            if y > #y1 b then ()
            else
              let
                fun col x =
                  if x > #x1 b then ()
                  else
                    let val i = 4 * (y * width + x)
                    in Word8Array.update (buf, i, r)
                     ; Word8Array.update (buf, i + 1, g)
                     ; Word8Array.update (buf, i + 2, bl)
                     ; Word8Array.update (buf, i + 3, a)
                     ; col (x + 1) end
              in col (#x0 b); row (y + 1) end
        in row (#y0 b) end

      fun drawText clip { x, y, text, color, scale } =
        let
          val sc = Int.max (1, scale)
          val left = Prim.iround x
          fun glyph (c, (cx, cy)) =
            if c = #"\n" then (left, cy + Font.height font * sc)
            else
              let
                val { w, h, bits } = Font.glyph font c
                fun dot (i, on) =
                  if on then
                    let val px = cx + (i mod w) * sc and py = cy + (i div w) * sc
                    in fill (inter (clip, { x0 = px, y0 = py
                                          , x1 = px + sc - 1, y1 = py + sc - 1 }), color) end
                  else ()
              in
                (* skip glyphs that lie outside the clip *)
                if cx > #x1 clip orelse cx + w * sc <= #x0 clip
                   orelse cy > #y1 clip orelse cy + h * sc <= #y0 clip
                then () else Array.appi dot bits;
                (cx + Font.advance font c * sc, cy)
              end
        in ignore (CharVector.foldl glyph (left, Prim.iround y) text) end

      fun step (cmd, (clip, stack)) =
        case cmd of
          C.Save => (clip, clip :: stack)
        | C.Restore => (case stack of c :: r => (c, r) | [] => (clip, stack))
        | C.Clip r => (inter (clip, boundsOf r), stack)
        | C.FillRect (r, color) =>
            (fill (inter (clip, boundsOf r), color); (clip, stack))
        | C.Text t => (drawText clip t; (clip, stack))
        | _ => raise Unsupported
    in
      fill (full, background);
      ignore (foldl step (full, []) scene);
      { width = width, height = height, data = Word8Array.vector buf }
    end
end
