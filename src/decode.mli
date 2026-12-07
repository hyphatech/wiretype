(** Reading a document by its description: every problem it has, but for one
    that ends reading, which is reported alone.

    Its page, with its examples:
    [$(opam var wiretype:doc)/pages/guide/reading.md]. *)

val run :
  ?max_depth:int ->
  ?max_problems:int ->
  ?placed:bool ->
  'a Shape.t ->
  string ->
  ('a, Problem.t list) result
(** [max_depth] is how deep a document may nest, 512 unless given and never more
    than 10,000: [[]] is nested one deep, and a limit of 0 reads a scalar alone,
    as any below it does. [max_problems] is how many problems are listed, 100
    unless given: past it, reading stops, and the list ends with a
    {!Problem.Too_many_problems}. A limit below 0 is 0. [placed], true unless
    given, gives each problem its place in the text; a text printed from a value
    has none a reader wrote. *)

val lines :
  ?max_depth:int ->
  ?max_problems:int ->
  'a Shape.t ->
  string ->
  ('a, Problem.t list) result list
(** As {!Wiretype.Json.decode_lines} says. *)

val default_max_problems : int
(** How many problems are listed unless a caller says. *)

val whole : string -> bool
(** Whether a number's text, as JSON writes one, is a whole number, read from
    its digits: [1.0000000000000000001] is not, though a double rounds it to
    one. *)

val written : 'a Shape.t -> 'a -> (Value.t, Unwritable.t) result
(** A value as the JSON it is written as. *)

val text : 'a Shape.t -> string -> ('a, Problem.t list) result
(** [Wiretype.of_text]. *)
