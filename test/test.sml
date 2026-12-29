structure Tests = struct open Harness structure J = Jpeg
fun bytes ws = Word8Vector.fromList (List.map Word8.fromInt ws)

fun run () = let
  val () = section "SOI detection"
  val () = checkBool "FF D8 is jpeg"     (true,  J.isJpeg (bytes [0xFF,0xD8,0x00]))
  val () = checkBool "PNG is not jpeg"   (false, J.isJpeg (bytes [0x89,0x50,0x4E,0x47]))
  val () = checkBool "too short"         (false, J.isJpeg (bytes [0xFF]))

  (* JFIF APP0: ident "JFIF\0" version 1.1 units=1(dpi) x=72 y=72 *)
  val app0 = [0xFF,0xE0,0x00,0x10]
             @ [0x4A,0x46,0x49,0x46,0x00]   (* "JFIF\0" *)
             @ [0x01,0x01]                   (* version 1.1 *)
             @ [0x01]                        (* units = dpi *)
             @ [0x00,0x48, 0x00,0x48]        (* x=72, y=72 *)
             @ [0x00,0x00]                   (* thumbnail 0x0 *)
  val sof0 = [0xFF,0xC0,0x00,0x11, 0x08, 0x00,0xF0, 0x01,0x40, 0x03]
             @ [0x01,0x22,0x00, 0x02,0x11,0x01, 0x03,0x11,0x01]
  val sos  = [0xFF,0xDA,0x00,0x08, 0x01,0x01,0x00,0x00,0x3F,0x00]
  val img  = bytes ([0xFF,0xD8] @ app0 @ sof0 @ sos @ [0xFF,0xD9])

  val () = section "decodeBaseline + dimensions"
  val (w, h) = J.decodeBaseline img
  val () = checkInt "width 320"  (320, w)
  val () = checkInt "height 240" (240, h)
  val () = checkBool "dimensions SOME" (true, J.dimensions img = SOME (320, 240))
  val () = checkBool "dimensions of garbage = NONE"
             (true, J.dimensions (bytes [0x00,0x01]) = NONE)

  val () = section "frameInfo SOF0 (baseline)"
  val fi = J.frameInfo img
  val () = checkBool "frameInfo SOME" (true, Option.isSome fi)
  val fiv = valOf fi
  val () = checkInt "precision 8" (8, #precision fiv)
  val () = checkInt "components 3" (3, #components fiv)
  val () = checkInt "sofType 0xC0" (0xC0, #sofType fiv)
  val () = checkBool "not progressive" (false, #progressive fiv)
  val () = checkInt "fi width" (320, #width fiv)

  val () = section "frameInfo SOF2 (progressive)"
  val sof2img = bytes ([0xFF,0xD8] @
                  [0xFF,0xC2,0x00,0x11, 0x08, 0x00,0x40, 0x00,0x80, 0x01]
                  @ [0x01,0x22,0x00, 0x02,0x11,0x01, 0x03,0x11,0x01]
                  @ [0xFF,0xD9])
  val fi2 = valOf (J.frameInfo sof2img)
  val () = checkInt "SOF2 width 128" (128, #width fi2)
  val () = checkInt "SOF2 height 64" (64, #height fi2)
  val () = checkInt "SOF2 sofType 0xC2" (0xC2, #sofType fi2)
  val () = checkBool "SOF2 progressive" (true, #progressive fi2)
  val () = checkInt "SOF2 grayscale 1 comp" (1, #components fi2)

  val () = section "segments enumeration"
  val segs = J.segments img
  val markers = List.map #marker segs
  val () = checkBool "starts with SOI" (true, List.hd markers = 0xD8)
  val () = checkBool "contains APP0" (true, List.exists (fn m => m = 0xE0) markers)
  val () = checkBool "contains SOF0" (true, List.exists (fn m => m = 0xC0) markers)
  val () = checkBool "contains SOS" (true, List.exists (fn m => m = 0xDA) markers)
  val () = checkBool "stops at SOS (last is SOS)" (true, #marker (List.last segs) = 0xDA)

  val () = section "markerName"
  val () = checkString "SOI" ("SOI", J.markerName 0xD8)
  val () = checkString "APP0" ("APP0", J.markerName 0xE0)
  val () = checkString "SOF0" ("SOF0", J.markerName 0xC0)
  val () = checkString "DQT" ("DQT", J.markerName 0xDB)
  val () = checkString "COM" ("COM", J.markerName 0xFE)

  val () = section "JFIF density/units"
  val jf = J.jfif img
  val () = checkBool "jfif SOME" (true, Option.isSome jf)
  val jfv = valOf jf
  val () = checkInt "version major 1" (1, #1 (#version jfv))
  val () = checkInt "version minor 1" (1, #2 (#version jfv))
  val () = checkInt "units dpi" (1, #units jfv)
  val () = checkInt "xDensity 72" (72, #xDensity jfv)
  val () = checkInt "yDensity 72" (72, #yDensity jfv)
  val () = checkBool "no JFIF -> NONE" (true, J.jfif sof2img = NONE)

  val () = section "comment (COM)"
  val com = [0xFF,0xFE,0x00,0x05] @ List.map Char.ord (String.explode "hey")
  val comImg = bytes ([0xFF,0xD8] @ app0 @ com @ sof0 @ sos @ [0xFF,0xD9])
  val () = checkBool "comment found" (true, J.comment comImg = SOME "hey")
  val () = checkBool "no comment -> NONE" (true, J.comment img = NONE)

  val () = section "EXIF orientation (best-effort)"
  (* APP1 Exif, big-endian TIFF, IFD0 with one tag 0x0112 (orientation) = 6 *)
  val tiff = [0x4D,0x4D, 0x00,0x2A, 0x00,0x00,0x00,0x08]   (* MM, 0x002A, IFD@8 *)
             @ [0x00,0x01]                                  (* 1 entry *)
             @ [0x01,0x12, 0x00,0x03, 0x00,0x00,0x00,0x01,  (* tag, type SHORT, count 1 *)
                0x00,0x06, 0x00,0x00]                        (* value 6 *)
             @ [0x00,0x00,0x00,0x00]                         (* next IFD = 0 *)
  val exifPayload = [0x45,0x78,0x69,0x66,0x00,0x00] @ tiff   (* "Exif\0\0" + TIFF *)
  val exifLen = 2 + List.length exifPayload
  val app1 = [0xFF,0xE1, (exifLen div 256) mod 256, exifLen mod 256] @ exifPayload
  val exifImg = bytes ([0xFF,0xD8] @ app1 @ sof0 @ sos @ [0xFF,0xD9])
  val () = checkBool "orientation = 6" (true, J.exifOrientation exifImg = SOME 6)
  val () = checkBool "no exif -> NONE" (true, J.exifOrientation img = NONE)

  val () = section "error paths"
  val () = checkRaises "non-jpeg raises" (fn () => J.decodeBaseline (bytes [0x00,0x01,0x02]))
  val () = checkRaises "jpeg without SOF raises"
             (fn () => J.decodeBaseline (bytes [0xFF,0xD8,0xFF,0xD9]))


  val soi = [0xFF,0xD8]
  val eoi = [0xFF,0xD9]
  fun text s = List.map Char.ord (String.explode s)
  fun seg marker payload =
    let val len = 2 + List.length payload
    in [0xFF, marker, len div 256, len mod 256] @ payload end
  (* the message of the Fail raised by decodeBaseline, or a note of what else *)
  fun failure ws =
    (ignore (J.decodeBaseline (bytes ws)); "no exception")
    handle Fail m => m | _ => "not Fail"
  fun triples v = List.map (fn { marker, offset, length } => (marker, offset, length)) (J.segments v)
  val noSOF = "no SOF marker found"

  val () = section "truncated segments"
  val () = checkBool "jfif, header only" (true, J.jfif (bytes [0xFF,0xD8,0xFF,0xE0,0x00,0x10]) = NONE)
  val () = checkBool "jfif, one byte short of yDensity"
             (true, J.jfif (bytes (soi @ List.take (app0, 15))) = NONE)
  val () = checkBool "jfif, density complete" (true, Option.isSome (J.jfif (bytes (soi @ List.take (app0, 16)))))
  val () = checkBool "comment cut by end of file"
             (true, J.comment (bytes [0xFF,0xD8,0xFF,0xFE,0x00,0x05,0x68]) = NONE)
  val () = checkBool "comment with length 0"
             (true, J.comment (bytes (soi @ [0xFF,0xFE,0x00,0x00] @ sof0)) = NONE)
  val () = checkBool "empty comment" (true, J.comment (bytes (soi @ seg 0xFE [] @ sof0)) = SOME "")
  val () = checkString "decodeBaseline, no length field" (noSOF, failure [0xFF,0xD8,0xFF,0xE0])
  val () = checkString "decodeBaseline, half a length field" (noSOF, failure [0xFF,0xD8,0xFF,0xE0,0x00])
  val () = checkString "decodeBaseline, length under 2" ("bad segment length", failure (soi @ [0xFF,0xE0,0x00,0x01]))
  (* no reader may raise, and decodeBaseline only Fail, on any prefix *)
  fun total ws =
    let
      val v = bytes ws
      val fi = J.frameInfo v
    in
      ignore (J.jfif v); ignore (J.comment v); ignore (J.exifOrientation v); ignore (J.segments v);
      (ignore (J.decodeBaseline v) handle Fail _ => ());
      J.dimensions v = Option.map (fn f => (#width f, #height f)) fi
    end
    handle _ => false
  val everything = soi @ app0 @ com @ app1 @ sof0 @ sos @ eoi
  val () = checkBool "every prefix of a file is handled"
             (true, List.all (fn k => total (List.take (everything, k)))
                      (List.tabulate (List.length everything + 1, fn k => k)))

  val () = section "fill bytes before a marker"
  val filled = bytes (soi @ [0xFF] @ sof0 @ [0xFF,0xFF,0xFF] @ sos @ eoi)
  val () = checkBool "dimensions" (true, J.dimensions filled = SOME (320, 240))
  val () = checkBool "frameInfo" (true, Option.isSome (J.frameInfo filled))
  val () = checkBool "segments" (true, triples filled = [(0xD8,0,0), (0xC0,3,17), (0xDA,25,8)])
  val () = checkBool "segments without fill"
             (true, triples img = [(0xD8,0,0), (0xE0,2,16), (0xC0,20,17), (0xDA,39,8)])
  (* the marker byte of APP0 is damaged; its payload must not hide the frame *)
  val damaged = bytes (soi @ [0xFF,0xFF] @ List.drop (app0, 2) @ sof0 @ sos @ eoi)
  val () = checkBool "0xFF 0x00 is not a marker"
             (true, triples damaged = [(0xD8,0,0), (0xC0,20,17), (0xDA,39,8)])
  val () = checkBool "0xFF 0x00 does not hide the frame" (true, J.dimensions damaged = SOME (320, 240))
  val () = checkString "only fill bytes" (noSOF, failure (soi @ [0xFF,0xFF,0xFF]))

  val () = section "headers end at EOI and SOS"
  val () = checkString "SOF after EOI" (noSOF, failure (soi @ eoi @ [0x00] @ sof0))
  val () = checkString "SOF after SOS" (noSOF, failure (soi @ sos @ sof0))
  val () = checkBool "frameInfo after EOI" (true, J.frameInfo (bytes (soi @ eoi @ sof0)) = NONE)
  val () = checkString "SOF without its component count" ("truncated SOF header", failure (soi @ List.take (sof0, 9)))
  val () = checkBool "SOF with its component count"
             (true, J.dimensions (bytes (soi @ List.take (sof0, 10))) = SOME (320, 240))

  val () = section "EXIF validation"
  fun orient tiff = J.exifOrientation (bytes (soi @ seg 0xE1 (text "Exif" @ [0,0] @ tiff) @ sof0 @ sos @ eoi))
  val be = [0x4D,0x4D,0x00,0x2A, 0x00,0x00,0x00,0x08, 0x00,0x01]
  val le = [0x49,0x49,0x2A,0x00, 0x08,0x00,0x00,0x00, 0x01,0x00]
  val () = checkBool "II, SHORT" (true, orient (le @ [0x12,0x01, 3,0, 1,0,0,0, 8,0, 0,0]) = SOME 8)
  val () = checkBool "II, LONG" (true, orient (le @ [0x12,0x01, 4,0, 1,0,0,0, 6,0,0,0]) = SOME 6)
  val () = checkBool "MM, LONG" (true, orient (be @ [0x01,0x12, 0,4, 0,0,0,1, 0,0,0,6]) = SOME 6)
  val () = checkBool "MM, LONG above 65535" (true, orient (be @ [0x01,0x12, 0,4, 0,0,0,1, 0,1,0,6]) = NONE)
  val () = checkBool "value 0" (true, orient (be @ [0x01,0x12, 0,3, 0,0,0,1, 0,0, 0,0]) = NONE)
  val () = checkBool "value 9" (true, orient (be @ [0x01,0x12, 0,3, 0,0,0,1, 0,9, 0,0]) = NONE)
  val () = checkBool "type BYTE" (true, orient (be @ [0x01,0x12, 0,1, 0,0,0,1, 0,6, 0,0]) = NONE)
  val () = checkBool "count 2" (true, orient (be @ [0x01,0x12, 0,3, 0,0,0,2, 0,6, 0,6]) = NONE)
  val entry6 = [0x01,0x12, 0,3, 0,0,0,1, 0,6, 0,0]
  val () = checkBool "bad magic"
             (true, orient ([0x4D,0x4D,0xBE,0xEF, 0,0,0,8, 0,1] @ entry6) = NONE)
  val () = checkBool "bad byte order"
             (true, orient ([0x58,0x58,0x2A,0x00, 8,0,0,0, 1,0, 0x12,0x01, 3,0, 1,0,0,0, 6,0, 0,0]) = NONE)
  val () = checkBool "IFD offset 0x80000000"
             (true, orient ([0x4D,0x4D,0x00,0x2A, 0x80,0,0,0, 0,1] @ entry6) = NONE)
  val () = checkBool "IFD outside the segment"
             (true, orient ([0x4D,0x4D,0x00,0x2A, 0,0,0x7F,0xFF, 0,1] @ entry6) = NONE)

  val () = section "metadata in a later APPn"
  val xmp = seg 0xE1 (text "http://ns.adobe.com/xap/1.0/" @ [0] @ text "<x/>")
  val avi = seg 0xE0 (text "AVI1" @ List.tabulate (10, fn _ => 0))
  val () = checkBool "Exif after XMP"
             (true, J.exifOrientation (bytes (soi @ xmp @ app1 @ sof0 @ sos)) = SOME 6)
  val () = checkBool "XMP only" (true, J.exifOrientation (bytes (soi @ xmp @ sof0 @ sos)) = NONE)
  val () = checkBool "JFIF after AVI1"
             (true, Option.map #xDensity (J.jfif (bytes (soi @ avi @ app0 @ sof0))) = SOME 72)

in Harness.run () end end
