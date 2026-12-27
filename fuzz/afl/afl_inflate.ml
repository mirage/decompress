(* The decoders of deflate data, [De.Inf] and [De.Inf.Ns], against zlib, on any
   input. The first byte chooses where the input is cut in two, and the second
   the size of the output buffer; the rest is the data. *)

open Reference

let w = De.make_window ~bits:15

let decode ~o data pieces =
  let src = Bstr.of_string data in
  let d = De.Inf.decoder `Manual ~o ~w in
  let size = De.bigstring_length o in
  let out = Buffer.create 1024 in
  let given = ref 0 and ended = ref false in
  let flush () =
    Buffer.add_string out
      (Bstr.sub_string o ~off:0 ~len:(size - De.Inf.dst_rem d)) in
  let rec go pieces =
    if Buffer.length out > max_output then Too_large
    else
      match De.Inf.decode d with
      | `Await -> (
        if !ended then Afl_input.fail "`Await after the end of input"
        ; match pieces with
          | (_, 0) :: pieces -> go pieces
          | (off, len) :: pieces ->
            De.Inf.src d src off len
            ; given := off + len
            ; go pieces
          | [] ->
            ended := true
            ; De.Inf.src d src 0 0
            ; go [])
      | `Flush -> flush () ; De.Inf.flush d ; go pieces
      | `End ->
        flush ()
        ; let rem = De.Inf.src_rem d in
          if !ended then End !given else End (!given - rem)
      | `Malformed m -> flush () ; error m in
  let ending = go pieces in
  Buffer.contents out, ending

(* From a string or a channel; [given ()] is how much it gave. *)
let decode_source ~o src ~given =
  let d = De.Inf.decoder src ~o ~w in
  let size = De.bigstring_length o in
  let out = Buffer.create 1024 in
  let flush () =
    Buffer.add_string out
      (Bstr.sub_string o ~off:0 ~len:(size - De.Inf.dst_rem d)) in
  let rec go () =
    if Buffer.length out > max_output then `Is Too_large
    else
      match De.Inf.decode d with
      | `Await -> Afl_input.fail "`Await from a string or a channel"
      | `Flush -> flush () ; De.Inf.flush d ; go ()
      | `End ->
        flush ()
        ; let rem = De.Inf.src_rem d in
          (* Past the end of the source, [src_rem] means nothing. *)
          if rem < 0 || rem > given () then `Ended
          else `Is (End (given () - rem))
      | `Malformed m ->
        flush ()
        ; `Is (error m) in
  let ending = go () in
  Buffer.contents out, ending

let reference data = inflate ~header:false data
let compare data ~what = compare_with ~what ~reference data

let check_ns data (out, ending) =
  (* Room for all the output, and a little more. *)
  let dst = De.bigstring_create (String.length out + 300) in
  match De.Inf.Ns.inflate (Bstr.of_string data) dst with
  | Ok (used, written) ->
    compare data ~what:"Inf.Ns" (out, ending)
      (Bstr.sub_string dst ~off:0 ~len:written, End used)
  | Error _ -> (
    match ending with
    | End _ -> Afl_input.fail "Inf.Ns: an error; zlib: no error"
    | _ -> ())

let cut_in_two input data =
  List.assoc "in two"
    (Afl_input.cuts ~at:(Char.code input.[0]) (String.length data))

let check input =
  if String.length input >= 2 then (
    let data = String.sub input 2 (String.length input - 2) in
    let size =
      match Char.code input.[1] land 7 with
      | 0 -> 1
      | 1 -> 7
      | 2 -> 300
      | 3 -> 32768
      | _ -> 65536 in
    let o = De.bigstring_create size in
    let expected = reference data in
    List.iter
      (fun (what, pieces) ->
        compare data ~what expected (decode ~o data pieces))
      (Afl_input.cuts ~at:(Char.code input.[0]) (String.length data))
    ; let compare_source what (out, ending) =
        let ending =
          match ending, snd expected with
          | `Is ending, _ | `Ended, (End _ as ending) -> ending
          | `Ended, _ -> End (String.length data) in
        compare data ~what expected (out, ending) in
      compare_source "from a string"
        (decode_source ~o (`String data) ~given:(fun () -> String.length data))
      ; let cut = snd (List.hd (cut_in_two input data)) in
        compare_source "from a channel"
          (Afl_input.with_channel ~cut data (fun ic ->
               let start = pos_in ic in
               decode_source ~o (`Channel ic) ~given:(fun () ->
                   pos_in ic - start)))
        ; if snd expected <> Too_large then check_ns data expected)

let () = Afl_input.run check
