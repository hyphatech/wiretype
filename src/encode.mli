(** Writing a value by its description, minified.

    Its page, with its examples:
    [$(opam var wiretype:doc)/pages/guide/writing.md]. *)

val max_depth : int
(** How deep a document may nest: what {!Decode.run} reads unless told
    otherwise, and so what is written. *)

val max_selves : int
(** How many descriptions of themselves a value is read or written through with
    nothing between: past it, the description goes round them and describes
    nothing. *)

exception Stop of Unwritable.t
(** A value that cannot be written, raised from where it is found to {!run}, or
    to the other format's writer, which hands it to its caller. *)

type path = Problem.segment list
(** Innermost first. *)

val fail : path -> Unwritable.code -> ('a, unit, string, 'b) format4 -> 'a
(** Raises {!Stop} at the place, with the sentence. *)

val enter : path -> int -> unit
(** Refuses a list or an object as deep as {!max_depth}, at its path cut as
    {!Sentence.too_deep} says. *)

val within : path -> (Problem.code * string) list -> unit
(** Refuses a value outside a bound, the first its description states. *)

(** What a writer refuses, the same in every format. *)

val not_utf8 : path -> 'a
val not_a_word : path -> string -> 'a
val name_not_text : path -> string -> 'a
val name_twice : path -> string -> 'a
val null_as_none : path -> 'a
val never_written : path -> Shape.about -> 'a
val member_never_written : path -> 'a
val not_its_union : path -> 'a

val listed :
  'tag Shape.t ->
  ('c, 'tag) Shape.case list ->
  ('c, 'k, 'tag) Shape.case_map ->
  bool
(** Whether a case is one of its union's: one listed over the same object whose
    tag is written alike, so a reader reads it as that case. *)

val unspellable : path -> string -> 'a
val only_itself : path -> 'a
val member_twice : path -> 'a

type 'o packed = Packed : ('o, 'c) Shape.cases -> 'o packed

val find_cases : ('o, 'f) Shape.fields -> 'o packed option
(** The object's union, the first declared if it has several: the one that is
    read and written. *)

val buffered : (Buffer.t -> 'a) -> 'a
(** [write] given the buffer the domain wrote its last document in, emptied, so
    a buffer grows to a document's size once, not on every write. *)

val run : ?indent:int -> 'a Shape.t -> 'a -> (string, Unwritable.t) result
(** [Error] is the first place that could not be written; [indent] as
    {!Wiretype.Json.encode} says. *)
