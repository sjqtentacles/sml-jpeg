structure Jpeg :> JPEG =
struct
  fun byte v i = Word8.toInt (Word8Vector.sub (v, i))

  fun isJpeg v =
    Word8Vector.length v >= 2 andalso byte v 0 = 0xFF andalso byte v 1 = 0xD8

  fun isSOF m =
    m >= 0xC0 andalso m <= 0xCF andalso m <> 0xC4 andalso m <> 0xC8 andalso m <> 0xCC

  fun isStandalone m =
    (m >= 0xD0 andalso m <= 0xD9) orelse m = 0x01

  type segment = { marker : int, offset : int, length : int }

  fun markerName m =
    if m >= 0xD0 andalso m <= 0xD7 then "RST" ^ Int.toString (m - 0xD0)
    else if m >= 0xE0 andalso m <= 0xEF then "APP" ^ Int.toString (m - 0xE0)
    else if isSOF m then "SOF" ^ Int.toString (m - 0xC0)
    else case m of
        0xD8 => "SOI" | 0xD9 => "EOI" | 0xC4 => "DHT" | 0xCC => "DAC"
      | 0xDB => "DQT" | 0xDD => "DRI" | 0xDA => "SOS" | 0xFE => "COM"
      | 0x01 => "TEM" | _ => "0x" ^ Int.fmt StringCvt.HEX m

  (* ---- core marker walk ---- *)

  (* The next marker at or after i, with the offset of its 0xFF. Any number of
     0xFF fill bytes may precede a marker, and 0xFF 0x00 is a stuffed data byte,
     not a marker (T.81 B.1.1.2, B.1.1.5). *)
  fun nextMarker v i =
    if i + 1 >= Word8Vector.length v then NONE
    else if byte v i <> 0xFF orelse byte v (i + 1) = 0xFF orelse byte v (i + 1) = 0
    then nextMarker v (i + 1)
    else SOME (byte v (i + 1), i)

  (* Marker and offset of the first SOF whose header fields are all present.
     Raises Fail if the headers end (EOI, SOS or end of data) without one. *)
  fun findFrame v =
    let
      val n = Word8Vector.length v
      fun scan i =
        case nextMarker v i of
            NONE => raise Fail "no SOF marker found"
          | SOME (m, i) =>
              if isSOF m then
                if i + 9 < n then (m, i) else raise Fail "truncated SOF header"
              else if m = 0xD9 orelse m = 0xDA then raise Fail "no SOF marker found"
              else if isStandalone m then scan (i + 2)
              else if i + 3 >= n then raise Fail "no SOF marker found"
              else
                let val len = byte v (i + 2) * 256 + byte v (i + 3)
                in if len < 2 then raise Fail "bad segment length"
                   else scan (i + 2 + len) end
    in
      if isJpeg v then scan 2 else raise Fail "not a JPEG (missing SOI)"
    end

  fun decodeBaseline v =
    let
      val (_, i) = findFrame v
      fun u16 i = byte v i * 256 + byte v (i + 1)
    in (u16 (i + 7), u16 (i + 5)) end

  fun dimensions v = SOME (decodeBaseline v) handle _ => NONE

  fun frameInfo v =
    let
      val (m, i) = findFrame v
      fun u16 i = byte v i * 256 + byte v (i + 1)
    in
      SOME { precision = byte v (i + 4)
           , height = u16 (i + 5)
           , width = u16 (i + 7)
           , components = byte v (i + 9)
           , sofType = m
           , progressive = (m = 0xC2) }
    end
    handle Fail _ => NONE

  (* enumerate segments up to and including SOS (or EOI) *)
  fun segments v =
    let
      val n = Word8Vector.length v
      fun u16 i = byte v i * 256 + byte v (i + 1)
      fun scan (i, acc) =
        case nextMarker v i of
          NONE => List.rev acc
        | SOME (m, i) =>
            if isStandalone m then
              let val seg = { marker = m, offset = i, length = 0 }
              in if m = 0xD9 then List.rev (seg :: acc)   (* EOI ends *)
                 else scan (i + 2, seg :: acc)
              end
            else if i + 3 >= n then List.rev acc
            else
              let
                val len = u16 (i + 2)
                val seg = { marker = m, offset = i, length = len }
              in
                if m = 0xDA then List.rev (seg :: acc)     (* SOS: stop, scan data follows *)
                else if len < 2 then List.rev (seg :: acc)
                else scan (i + 2 + len, seg :: acc)
              end
    in
      if isJpeg v then scan (2, [ { marker = 0xD8, offset = 0, length = 0 } ])
      else []
    end

  (* ---- payloads ---- *)

  (* The bytes after the length field, cut short if the file ends first. *)
  fun payload v ({ offset, length, ... } : segment) =
    let
      val start = offset + 4
      val stop = Int.min (Word8Vector.length v, offset + 2 + length)
    in
      if stop <= start then ""
      else Byte.bytesToString
             (Word8VectorSlice.vector (Word8VectorSlice.slice (v, start, SOME (stop - start))))
    end

  (* Payload of the first segment with this marker and leading identifier. *)
  fun findPayload v (wanted, ident) =
    List.find (String.isPrefix ident)
      (List.map (payload v)
         (List.filter (fn (s : segment) => #marker s = wanted) (segments v)))

  (* ---- JFIF ---- *)

  fun jfif v =
    case findPayload v (0xE0, "JFIF") of
        NONE => NONE
      | SOME p =>
          (* "JFIF\0" identifier (5 bytes) then version(2) units(1) x(2) y(2) *)
          if String.size p < 12 then NONE
          else
            let fun at i = Char.ord (String.sub (p, i))
            in
              SOME { version = (at 5, at 6)
                   , units = at 7
                   , xDensity = at 8 * 256 + at 9
                   , yDensity = at 10 * 256 + at 11 }
            end

  fun comment v =
    case List.find (fn (s : segment) => #marker s = 0xFE) (segments v) of
        NONE => NONE
      | SOME s =>
          let val p = payload v s
          in if String.size p = #length s - 2 then SOME p else NONE end

  (* ---- EXIF orientation (best effort) ---- *)

  fun exifOrientation v =
    case findPayload v (0xE1, "Exif") of
        NONE => NONE
      | SOME p =>
          let
            (* offsets count from the TIFF header, after "Exif\0\0"; reading
               past the payload raises Subscript *)
            fun at i = Char.ord (String.sub (p, i + 6))
            val bigEndian = at 0 = 0x4D
            fun rd16 i =
              if bigEndian then at i * 256 + at (i + 1)
              else at (i + 1) * 256 + at i
            (* A payload is under 64 KiB, so a value that needs the high half
               is out of range here; refusing it also keeps clear of Overflow. *)
            fun rd32 i =
              let val (hi, lo) = if bigEndian then (rd16 i, rd16 (i + 2))
                                 else (rd16 (i + 2), rd16 i)
              in if hi <> 0 then raise Subscript else lo end
            fun orientation e =
              let
                val value = case rd16 (e + 2) of
                                3 => rd16 (e + 8)    (* SHORT *)
                              | 4 => rd32 (e + 8)    (* LONG *)
                              | _ => 0
              in
                if rd32 (e + 4) = 1 andalso value >= 1 andalso value <= 8
                then SOME value else NONE
              end
            (* walk IFD0 entries (12 bytes each) looking for tag 0x0112 *)
            fun findTag (e, count) =
              if count = 0 then NONE
              else if rd16 e = 0x0112 then orientation e
              else findTag (e + 12, count - 1)
          in
            if at 0 = at 1 andalso (at 0 = 0x4D orelse at 0 = 0x49) andalso rd16 2 = 42
            then let val ifd = rd32 4 in findTag (ifd + 2, rd16 ifd) end
            else NONE
          end
          handle Subscript => NONE
end
