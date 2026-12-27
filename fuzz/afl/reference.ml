(* What zlib says of an input. *)

type ending =
  | End of int  (** the bytes of input that were used *)
  | Truncated
  | Malformed of string
  | Too_large  (** the output goes past [max_output]: the rest is not decoded *)

let max_output = 1 lsl 18

let ending_to_string = function
  | End n -> Printf.sprintf "end after %d bytes" n
  | Truncated -> "truncated"
  | Malformed m -> "malformed: " ^ m
  | Too_large -> "too large"

let obuf = Bytes.create 65536

(* [data] from [off], as deflate data, or as zlib's format if [header]. *)
let inflate ?(off = 0) ~header data =
  let z = Zlib.inflate_init header in
  let out = Buffer.create 1024 in
  let rec go pos =
    if Buffer.length out > max_output then Too_large
    else
      match
        Zlib.inflate_string z data pos
          (String.length data - pos)
          obuf 0 (Bytes.length obuf) Zlib.Z_SYNC_FLUSH
      with
      | finished, used_in, used_out ->
        Buffer.add_subbytes out obuf 0 used_out
        ; let pos = pos + used_in in
          if finished then End pos
          else if used_in = 0 && used_out = 0 then Truncated
          else go pos
      | exception Zlib.Error (_, "Z_BUF_ERROR") -> Truncated
      | exception Zlib.Error (_, m) -> Malformed m in
  let ending = go off in
  Zlib.inflate_end z
  ; Buffer.contents out, ending

(* Whether the start of a gzip file is as RFC 1952 says, and where its deflate
   data begins. *)
let gzip_header data =
  let n = String.length data in
  let exception Short in
  let byte i = if i < n then Char.code data.[i] else raise Short in
  let u16 i = byte i lor (byte (i + 1) lsl 8) in
  let rec after_zero i = if byte i = 0 then i + 1 else after_zero (i + 1) in
  match
    if byte 0 <> 0x1f || byte 1 <> 0x8b then Error "magic"
    else if byte 2 <> 8 then Error "method"
    else if byte 3 land 0xe0 <> 0 then Error "reserved flags"
    else
      let flags = byte 3 in
      ignore (byte 9)
      ; let i = 10 in
        let i = if flags land 4 <> 0 then i + 2 + u16 i else i in
        if i > n then raise Short
        ; let i = if flags land 8 <> 0 then after_zero i else i in
          let i = if flags land 16 <> 0 then after_zero i else i in
          if flags land 2 = 0 then Ok i
          else
            let crc = Zlib.update_crc_string 0l data 0 i in
            if Int32.to_int crc land 0xffff <> u16 i then Error "header's CRC"
            else Ok (i + 2)
  with
  | r -> (r :> (int, string) result)
  | exception Short -> Error "short"

(* The first member of a gzip file. *)
let gunzip data =
  match gzip_header data with
  | Error "short" -> "", Truncated
  | Error m -> "", Malformed m
  | Ok off -> (
    match inflate ~off ~header:false data with
    | out, End pos ->
      if pos + 8 > String.length data then out, Truncated
      else
        let crc = Zlib.update_crc_string 0l out 0 (String.length out) in
        let u32 i =
          let b j = Int32.of_int (Char.code data.[i + j]) in
          Int32.(
            logor (b 0)
              (logor
                 (shift_left (b 1) 8)
                 (logor (shift_left (b 2) 16) (shift_left (b 3) 24)))) in
        if u32 pos <> crc then out, Malformed "CRC"
        else if u32 (pos + 4) <> Int32.of_int (String.length out) then
          out, Malformed "length"
        else out, End (pos + 8)
    | r -> r)

let is_prefix a b =
  let n = min (String.length a) (String.length b) in
  String.sub a 0 n = String.sub b 0 n

(* An error of decompress. *)
let error = function "Unexpected end of input" -> Truncated | m -> Malformed m

(* [got] is what decompress says of [data], and [expected] what [reference] does.
   Both must agree on whether the data is valid, on the output, and on where the
   data ends. Of invalid data, one may see the end before the error, and give
   more or less of the output before. *)
let compare_with ~what ~reference data expected got =
  let out, ending = expected and out', ending' = got in
  (* zlib sometimes reads up to 4 bytes more before it reports an error. If
     decompress finds one where zlib only misses the rest of the input, zlib must
     find one too with more input, whatever it is. *)
  let malformed_later () =
    List.for_all
      (fun c ->
        match reference (data ^ String.make 4 c) with
        | _, Malformed _ -> true
        | _ -> false)
      ['\x00'; '\x55'; '\xff'] in
  let same =
    match ending, ending' with
    | End n, End n' -> n = n' && out = out'
    | Truncated, Malformed _ -> is_prefix out out' && malformed_later ()
    | Truncated, Truncated
    | Malformed _, (Truncated | Malformed _)
    | Too_large, _
    | _, Too_large ->
      (* One may stop at the limit, and the other just before its end. *)
      is_prefix out out'
    | _ -> false in
  if not same then
    Afl_input.fail "%s: %s, %d bytes of output; zlib: %s, %d bytes%s" what
      (ending_to_string ending') (String.length out') (ending_to_string ending)
      (String.length out)
      (if is_prefix out out' then "" else ", not the same")
