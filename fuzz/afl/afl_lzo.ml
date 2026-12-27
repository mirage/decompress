(* LZO. The first byte chooses what is done with the rest: decode it, whatever
   it is, in the two ways, which must agree (minilzo's decoder is not safe on
   any input); or encode it, with this library or with minilzo, and decode it
   with both. *)

let wrkmem = Lzo.make_wrkmem ()
let max_output = 1 lsl 16

let decode data =
  let input = Bstr.of_string data in
  let output = Bstr.create max_output in
  match Lzo.uncompress input output, Lzo.uncompress_with_buffer input with
  | Ok a, Ok b ->
    if Bstr.to_string a <> b then Afl_input.fail "the two decoders differ"
  | Error _, Error _ -> ()
  | Ok _, Error _ -> Afl_input.fail "only uncompress_with_buffer fails"
  | Error _, Ok b ->
    if String.length b <= max_output then Afl_input.fail "only uncompress fails"

let decode_encoded ~by data encoded =
  let input = Bstr.of_string encoded in
  let n = String.length data in
  let check decoder = function
    | Ok s when s = data -> ()
    | Ok _ -> Afl_input.fail "%s, encoded by %s: another output" decoder by
    | Error e ->
      Afl_input.fail "%s, encoded by %s: %s" decoder by
        (Format.asprintf "%a" Lzo.pp_error e) in
  check "uncompress"
    (Result.map Bstr.to_string (Lzo.uncompress input (Bstr.create n)))
  ; check "uncompress_with_buffer" (Lzo.uncompress_with_buffer input)
  ; let dst = Bytes.create n in
    let n' =
      Minilzo.uncompress ~src:encoded ~src_off:0
        ~src_len:(String.length encoded) ~dst ~dst_off:0 in
    check "minilzo" (Ok (Bytes.sub_string dst 0 n'))

(* What the encoders may write, at most. *)
let bound n = n + (n / 16) + 64 + 3

let encode data =
  let n = String.length data in
  let output = Bstr.create (bound n) in
  let len = Lzo.compress (Bstr.of_string data) output wrkmem in
  decode_encoded ~by:"compress" data (Bstr.sub_string output ~off:0 ~len)

let encode_minilzo data =
  let n = String.length data in
  let dst = Bytes.create (bound n) in
  let len = Minilzo.compress ~src:data ~src_off:0 ~src_len:n ~dst ~dst_off:0 in
  decode_encoded ~by:"minilzo" data (Bytes.sub_string dst 0 len)

let check input =
  if String.length input >= 2 then
    let data = String.sub input 1 (String.length input - 1) in
    match input.[0] with
    | 'd' -> decode data
    | 'm' -> encode_minilzo data
    | _ -> encode data

let () = Afl_input.run check
