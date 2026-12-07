(** What could not be written: where in the value, a code a caller branches on,
    and a sentence about that one place. Writing stops at the first, since a
    document written in part is no document.

    Its documents, a page for each part: [$(opam var wiretype:doc)/llms.txt]. *)

type code =
  | Read_only
      (** a description made only to read: a member or a union with no [enc], a
          {!Wiretype.map} or a {!Wiretype.kind} with no [print], an
          {!Wiretype.any} with no [enc] *)
  | Unspellable
      (** a value its kind cannot write: a date past the year 9999; or any
          value, where its description is only itself; or what TOML cannot
          write: a null, a document that is not a table *)
  | Not_utf8  (** text that is not UTF-8, which no JSON reader takes *)
  | Repeated_member
      (** a member, or a map's name, written twice (RFC 7493 §2.3) *)
  | Name_not_text  (** a map's name its key's description writes as no text *)
  | Too_deep
      (** nested past what {!Wiretype.Json.decode} reads by default: at the
          first 16 segments of its path, a place the value has, where a deeper
          path would be a line no log keeps; its sentence says how many levels
          below *)
  | Out_of_bounds
      (** a value outside a bound its description states -- a least or a most, a
          multiple, a length or a count -- which {!Wiretype.Json.decode} would
          refuse: its sentence is the one a reader says, which names the bound
      *)

val code_to_string : code -> string
(** [read_only], [not_utf8], ...: the word a log or a client reads. *)

type t = { at : Problem.segment list; code : code; message : string }
(** [at] is the path from the root, as {!Problem.path} prints it. *)

val to_string : t -> string
(** One line for a log: where, the sentence, the code. *)
