(* The encoders: zlib must decode what they give, to the same bytes. The first
   byte chooses the format and the level; the second, the size of the buffers and
   of the queue; the third, the pieces of the input; the rest is the input. The smallest output
   buffer has room for gzip's header, 10 bytes: with less, the encoder does not
   end. *)

open Reference

(* Zeroed, for the same input to do the same thing each time. *)
let create len =
  let b = De.bigstring_create len in
  Bigarray.Array1.fill b '\000'
  ; b

let refill ~piece data =
  let pos = ref 0 in
  fun buf ->
    let len =
      min (min piece (De.bigstring_length buf)) (String.length data - !pos)
    in
    Bstr.blit_from_string data ~src_off:!pos buf ~dst_off:0 ~len
    ; pos := !pos + len
    ; len

(* [gunzip] checks the rest of the header. *)
let check_gzip_header s ~mtime ~filename ~comment =
  if String.get_int32_le s 4 <> mtime then
    Afl_input.fail "Gz: the date is %lx, not %lx" (String.get_int32_le s 4)
      mtime
  ; let field = function Some f -> f ^ "\000" | None -> "" in
    let fields = field filename ^ field comment in
    if String.sub s 10 (String.length fields) <> fields then
      Afl_input.fail "Gz: other names in the header"

let check input =
  if String.length input >= 3 then
    let c i = Char.code input.[i] in
    let data = String.sub input 3 (String.length input - 3) in
    let level = (c 0 lsr 2) mod 10 in
    let bits = 8 + (c 1 lsr 5) in
    let size = [|16; 40; 300; 65536|].(c 1 land 3) in
    let queue = 1 lsl [|2; 4; 8; 12|].((c 1 lsr 2) land 3) in
    let piece = 1 + (c 2 * c 2) in
    let i = create 65536 and o = create size in
    let out = Buffer.create 1024 in
    let flush buf len =
      Buffer.add_string out (Bstr.sub_string buf ~off:0 ~len) in
    let refill = refill ~piece data in
    let q = De.Queue.create queue in
    let what, expected =
      match c 0 land 3 with
      | 0 ->
        let w = De.Lz77.make_window ~bits:15 in
        De.Higher.compress ~w ~q ~refill ~flush i o
        ; "De", inflate ~header:false (Buffer.contents out)
      | 1 ->
        let w = De.Lz77.make_window ~bits in
        Zl.Higher.compress ~level ~w ~q ~refill ~flush i o
        ; "Zl", inflate ~header:true (Buffer.contents out)
      | 2 ->
        let w = De.Lz77.make_window ~bits in
        let mtime = Int32.of_int (c 2 * 0x01020304) in
        let some b s = if c 2 land b <> 0 then Some s else None in
        let filename = some 1 "name" and comment = some 2 "comment" in
        let hcrc = c 2 land 4 <> 0 in
        let cfg = Gz.Higher.configuration ~hcrc Gz.Unix (fun () -> mtime) in
        Gz.Higher.compress ~level ?filename ?comment ~w ~q ~refill ~flush () cfg
          i o
        ; let encoded = Buffer.contents out in
          check_gzip_header encoded ~mtime ~filename ~comment
          ; "Gz", gunzip encoded
      | _ -> (
        (* From level 5, [Def.Ns] writes nothing: it is still to be done. *)
        let level = level mod 5 in
        let len = String.length data in
        let dst = create (De.Def.Ns.compress_bound len) in
        match De.Def.Ns.deflate ~level (Bstr.of_string data) dst with
        | Ok n ->
          flush dst n
          ; "Def.Ns", inflate ~header:false (Buffer.contents out)
        | Error _ -> Afl_input.fail "Def.Ns: an error, level %d" level) in
    match expected with
    | out', End n when out' = data && n = Buffer.length out -> ()
    | out', (Too_large as e) when is_prefix data out' -> ignore e
    | out', e ->
      Afl_input.fail
        "%s, level %d, window %d, queue %d, output %d, pieces %d: %d bytes in; \
         zlib: %s of %d, %d bytes%s"
        what level bits queue size piece (String.length data)
        (ending_to_string e) (Buffer.length out) (String.length out')
        (if is_prefix data out' then "" else ", not the same")

let () = Afl_input.run check
