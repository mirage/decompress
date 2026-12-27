(* [Gz.Inf], [Zl.Inf] and [Zl.Inf.Ns] on any input, against zlib and a reader of
   gzip's header. The first byte chooses where the input is cut in two; the
   second, the format and the size of the output buffer; the rest is the data. *)

open Reference

type 'd step =
  [ `Await of 'd | `Flush of 'd | `End of 'd | `Malformed of string ]

type src = [ `Channel of in_channel | `String of string | `Manual ]

type 'd decoder = {
    make: src -> De.bigstring -> 'd
  ; decode: 'd -> 'd step
  ; src: 'd -> De.bigstring -> int -> int -> 'd
  ; src_rem: 'd -> int
  ; dst_rem: 'd -> int
  ; flush: 'd -> 'd
}

let gz =
  let open Gz.Inf in
  {
    make= (fun src o -> decoder src ~o)
  ; decode= (fun d -> (decode d :> _ step))
  ; src
  ; src_rem
  ; dst_rem
  ; flush
  }

let zl =
  let open Zl.Inf in
  let allocate bits = De.make_window ~bits in
  {
    make= (fun src o -> decoder src ~o ~allocate)
  ; decode= (fun d -> (decode d :> _ step))
  ; src
  ; src_rem
  ; dst_rem
  ; flush
  }

(* [await d] gives more input to [d], and [given ()] is how much it was given. *)
let decode t d ~o ~await ~given =
  let out = Buffer.create 1024 in
  let flush d =
    let len = De.bigstring_length o - t.dst_rem d in
    Buffer.add_string out (Bstr.sub_string o ~off:0 ~len) in
  let rec go d =
    if Buffer.length out > max_output then Too_large
    else
      match t.decode d with
      | `Await d -> go (await d)
      | `Flush d ->
        flush d
        ; go (t.flush d)
      | `End d ->
        flush d
        ; End (given () - t.src_rem d)
      | `Malformed m -> error m in
  let ending = go d in
  Buffer.contents out, ending

let decode_pieces t ~o data pieces =
  let src = Bstr.of_string data in
  let given = ref 0 and ended = ref false in
  let pieces = ref (List.filter (fun (_, len) -> len > 0) pieces) in
  let await d =
    match !pieces with
    | (off, len) :: rest ->
      pieces := rest
      ; given := off + len
      ; t.src d src off len
    | [] ->
      if !ended then Afl_input.fail "`Await after the end of input"
      ; ended := true
      ; t.src d src 0 0 in
  decode t (t.make `Manual o) ~o ~await ~given:(fun () -> !given)

let no_await _ = Afl_input.fail "`Await from a string or a channel"

let decode_string t ~o data =
  decode t
    (t.make (`String data) o)
    ~o ~await:no_await
    ~given:(fun () -> String.length data)

let decode_channel t ~o ic =
  let start = pos_in ic in
  decode t
    (t.make (`Channel ic) o)
    ~o ~await:no_await
    ~given:(fun () -> pos_in ic - start)

let check_decoder t ~o ~at ~reference data =
  let expected = reference data in
  let compare_with ~what = compare_with ~what ~reference data in
  let ways = Afl_input.cuts ~at (String.length data) in
  List.iter
    (fun (what, pieces) ->
      compare_with ~what expected (decode_pieces t ~o data pieces))
    ways
  ; compare_with ~what:"from a string" expected (decode_string t ~o data)
  ; let cut = snd (List.hd (List.assoc "in two" ways)) in
    compare_with ~what:"from a channel" expected
      (Afl_input.with_channel ~cut data (decode_channel t ~o))

let zlib data = inflate ~header:true data

let check_ns data (out, ending) =
  let dst = De.bigstring_create (String.length out + 300) in
  match Zl.Inf.Ns.inflate (Bstr.of_string data) dst, ending with
  | Ok (used, written), _ ->
    compare_with ~what:"Zl.Inf.Ns" ~reference:zlib data (out, ending)
      (Bstr.sub_string dst ~off:0 ~len:written, End used)
  | Error _, End _ -> Afl_input.fail "Zl.Inf.Ns: an error; zlib: no error"
  | Error _, _ -> ()

let check input =
  if String.length input >= 2 then (
    let data = String.sub input 2 (String.length input - 2) in
    let at = Char.code input.[0] and choice = Char.code input.[1] in
    let size = [|1; 300; 65536; 65536|].((choice lsr 1) land 3) in
    let o = De.bigstring_create size in
    if choice land 1 = 0 then check_decoder gz ~o ~at ~reference:gunzip data
    else check_decoder zl ~o ~at ~reference:zlib data
    ; let expected = zlib data in
      if snd expected <> Too_large then check_ns data expected)

let () = Afl_input.run check
