(** A TOML 1.1 document: read whole, kept to the byte.

    Its page, with its examples: [$(opam var wiretype:doc)/pages/guide/toml.md].
*)

type t

val parse : ?max_depth:int -> string -> (t, Problem.t list) result
(** The text read as TOML 1.1, or every problem that makes it not TOML, each at
    its place: text that is not TOML is reported alone, a key or a table given
    twice beside every other. [max_depth] is how deep the document may nest, as
    JSON's reader counts it: the document's own table is one level, as JSON's
    top object is, and each table and array inside it one more, whether a
    header, a dotted key or brackets make it, so a limit of 0 reads no document;
    512 unless given and never more than 10,000. An integer past 64 bits is too
    large, or too small, for TOML says one that cannot be held exactly is an
    error; a fraction of a second past the nanosecond is dropped, as TOML
    allows. *)

val to_string : t -> string
(** The text it was read from, byte for byte: every comment, every space, every
    spelling. *)

val write : 'a Shape.t -> t -> 'a -> (t, Unwritable.t) result
(** The document with the value written into it by its description, as a person
    would edit it, every other byte kept: a member whose value reads as the
    document's stays as it is spelt; one that changed is replaced in place, its
    key, spaces and comment kept; one the value no longer has, or set back to
    its default, is removed with its lines and the comment lines right above
    them; one it adds goes after its table's last, laid out as that one is, and
    a table after its table's last, under its own header -- or, under a table of
    dotted keys, as an inline table on a dotted line of its own. An array of
    tables is matched element by element. A member the description does not
    declare stays; in a map or any value, every member is the value's.

    [Error] is what {!Wiretype.Toml.encode} refuses. *)
