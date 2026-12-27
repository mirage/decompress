(** Where the inputs of a harness come from. *)

val run : (string -> unit) -> unit
(** [run check] checks the input that AFL gives on the standard input, or each
    of the files, and of the files of the directories, given as arguments. An
    exception fails. *)

val fail : ('a, unit, string, 'b) format4 -> 'a
(** Says what is wrong, and ends with a signal, which AFL counts as a crash. *)

val cuts : at:int -> int -> (string * (int * int) list) list
(** [cuts ~at n] are ways to give [n] bytes in pieces, as offsets and lengths:
    at once, in two pieces cut at a place that [at] chooses, and one at a time.
*)

val with_channel : cut:int -> string -> (in_channel -> 'a) -> 'a
(** [with_channel ~cut data f] is [f ic], where [ic] gives [data], its first
    [cut] bytes in one read and the rest in the next ones. (A channel reads
    65536 bytes of its file at a time, and first gives what it has left of them:
    [data] follows bytes that were read before.) *)
