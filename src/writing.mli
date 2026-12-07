(* The bytes a document's integers and text are written as, straight into
   the buffer: no string is made on the way.

   Its documents, a page for each part: [$(opam var wiretype:doc)/llms.txt]. *)

val int : Buffer.t -> int -> unit
(** Its decimal digits, as [string_of_int] spells them. *)

val int64 : Buffer.t -> int64 -> unit
(** Its decimal digits, as [Int64.to_string] spells them. *)

val string : Buffer.t -> string -> unit
(** Quoted, with what RFC 8259 §7 requires escaped, and DEL beside the control
    characters. The bytes are written as they are. *)

val utf_8 : Buffer.t -> string -> bool
(** {!string} where the text is UTF-8, checked in the same pass, as
    [String.is_valid_utf_8] checks it; [false] where it is not, with a part of
    it written. *)
