(* Writing a value by its description as a TOML 1.0 document, and the tree
   it is written from, which Document.write compares with a document.

   Its documents, a page for each part: [$(opam var wiretype:doc)/llms.txt]. *)

type scalar = Toml_tree.scalar =
  | Bool of bool
  | Int of int64
  | Float of float
  | String of string
  | Dated of Toml_tree.dated

type node = Scalar of scalar | Array of node list | Table of table

and table = {
  members : member list;
  declared : declared Lazy.t;  (** what an edit asks of a table alone *)
}

and member = {
  name : string;
  node : node;
  described : described;  (** what its value is written by *)
  default : bool;
      (** written as its absent is; found only where [tree] is asked to *)
}

(** The names of a table that are the value's: every one of a map's or any
    value's, and of an object's those its description writes. *)
and declared = Every | Only of string list

(** A member's description, whatever the type it describes: what an edit reads
    the document's member by, to find whether it is the value. *)
and described = Described : 'a Shape.t -> described

val tree : defaults:bool -> 'a Shape.t -> 'a -> (table, Unwritable.t) result
(** The value as the document's table, refused as {!run} refuses it. *)

val node : 'a Shape.t -> 'a -> node option
(** The value as a member's node, none where it is left out or cannot be
    written. *)

val run : 'a Shape.t -> 'a -> (string, Unwritable.t) result
(** As {!Wiretype.Toml.encode} says. *)

val to_value : node -> Value.t

val same : Value.t -> Value.t -> bool
(** Whether two values read alike: an integer as the float it is whole as, a
    table's members in any order. *)

val elements_of : node -> table list option
(** A list of tables, which is written as an array of tables. *)

val key : Buffer.t -> string -> unit
(** Bare where TOML allows, quoted otherwise. *)

val inline : Buffer.t -> node -> unit
(** On one line: an array in brackets, a table in braces. *)

val section : Buffer.t -> string list -> table -> unit
(** The table under its header [keys] -- none for the document's -- with its
    lines, then each table inside it under its own. *)

val tables_at : Buffer.t -> string list -> table list -> unit
(** Each element under the header [[keys]]. *)
