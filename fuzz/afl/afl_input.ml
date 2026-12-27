let current = ref ""

let fail fmt =
  Printf.ksprintf
    (fun m ->
      prerr_endline m
      ; if !current <> "" then prerr_endline ("in " ^ !current)
      ; flush stderr
      ; if Sys.win32 then exit 3
      ; Unix.kill (Unix.getpid ()) Sys.sigabrt
      ; exit 3)
    fmt

(* Not an [in_channel]: in persistent mode, AFL writes each input over the last
   one and rewinds the file, which a channel would not see. *)
let read_stdin () =
  let chunk = Bytes.create 65536 and b = Buffer.create 65536 in
  let rec go () =
    match Unix.read Unix.stdin chunk 0 (Bytes.length chunk) with
    | 0 -> Buffer.contents b
    | n ->
      Buffer.add_subbytes b chunk 0 n
      ; go () in
  go ()

let read_file f =
  let ic = open_in_bin f in
  let s = really_input_string ic (in_channel_length ic) in
  close_in ic ; s

let run check =
  let check input =
    try check input with e -> fail "exception: %s" (Printexc.to_string e) in
  match List.tl (Array.to_list Sys.argv) with
  | [] -> Persistent.run (fun () -> check (read_stdin ()))
  | paths ->
    let files p =
      if Sys.is_directory p then
        List.map (Filename.concat p)
          (List.sort compare (Array.to_list (Sys.readdir p)))
      else [p] in
    List.iter
      (fun f ->
        current := f
        ; check (read_file f))
      (List.concat (List.map files paths))

let cuts ~at n =
  let in_two =
    let cut = if n = 0 then 0 else at * 257 mod (n + 1) in
    [0, cut; cut, n - cut] in
  [
    "at once", [0, n]; "in two", in_two
  ; ( "byte by byte"
    , List.init (min n 4096) (fun i -> if i = 4095 then i, n - i else i, 1) )
  ]

let buffer = 65536
let padding = Bytes.make buffer ' '

let file =
  lazy
    (let name = Filename.temp_file "decompress" ".fuzz" in
     at_exit (fun () -> try Sys.remove name with Sys_error _ -> ())
     ; name)

let with_channel ~cut data f =
  let start = buffer - min cut (buffer - 1) in
  let name = Lazy.force file in
  let oc = open_out_bin name in
  output oc padding 0 start
  ; output_string oc data
  ; close_out oc
  ; let ic = open_in_bin name in
    really_input ic (Bytes.create start) 0 start
    ; let r = try f ic with e -> close_in ic ; raise e in
      close_in ic ; r
