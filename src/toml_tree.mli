(* A TOML 1.1 document as its reader built it: every table with its
   members in the order the text first gives them, and where in the text
   each is, so what a description finds wrong is said at its place.

   Its documents, a page for each part: [$(opam var wiretype:doc)/llms.txt]. *)

(** What TOML writes as a date or a time. *)
type dated =
  | Date_time of Value.Date_time.t  (** an offset or a local date-time *)
  | Date of Value.Date.t  (** a local date *)
  | Time of Value.Time.t  (** a local time *)

(** A value written on its own, which nothing else is. *)
type scalar =
  | Bool of bool
  | Int of int64
  | Float of float  (** [inf] and [nan] among them *)
  | String of string
  | Dated of dated

type table = {
  members : member list;
  at : int;
      (** where it is first given: its header's name, its first dotted key, its
          brace; 0 for the document *)
  given : given;
}

(** How a table is given, and where what is its own ends. *)
and given =
  | Root of { stop : int }
      (** the document, its own lines ending where the first header's line
          starts, or the text does *)
  | Header of { header : int; stop : int }
      (** by its header, whose name is at [header] -- past [at] where a table
          inside it was given first --, its section ending where the next
          header's line starts, or the text does *)
  | Element of { stop : int }  (** an element of an array of tables, so too *)
  | Implicit
      (** as a step of another table's header, with no lines of its own *)
  | Dotted  (** by dotted keys, among its parent's lines *)
  | Inline of { stop : int }  (** in braces, closed at [stop] *)

and member = {
  name : string;
  key_at : int;  (** the key that first gives it *)
  value : node;
}

and node =
  | Scalar of { value : scalar; at : int; stop : int }
      (** a string, a number, a boolean, a date or a time, written from [at] to
          [stop] *)
  | Array of { items : node list; at : int; stop : int }
      (** written in brackets, from [at] to [stop] *)
  | Tables of { elements : table list; at : int }
      (** an array of tables, at its first header *)
  | Table of table
  | Unheld of { nearest : float; whole : bool; at : int; stop : int }
      (** a number past what holds it -- an integer past 64 bits, which hold
          every TOML integer, where [whole], a float past a double otherwise --
          and the double nearest it; only a tree read to be read by a
          description holds one, which says so as that description says it *)

type t = { text : string; root : table }

val default_depth : int
val deepest : int

(** What the parser does with a number past what holds it: refuses it, as a
    document is refused that holds one, or keeps it as {!Unheld}, for a reader
    by a description to refuse in its words. *)
type unheld = Refused | Kept

val parse :
  ?max_depth:int ->
  ?max_problems:int ->
  unheld:unheld ->
  string ->
  (t, Problem.t list) result
(** As {!Toml_document.parse} says; past [max_problems], where it is given,
    those found and that there were more, as JSON's reader says it. *)

val unheld : nearest:float -> whole:bool -> Problem.code * string
(** How a number past what holds it is refused where nothing describes it: an
    integer past 64 bits, which hold every TOML integer, in the words JSON's
    reader says it in, and a float past a double too large to be read, as JSON's
    reader says of any number. *)

val value : node -> Value.t
(** The node as any value: a table an [Object], its members in the order the
    text first gives them; an array of tables an [Array]; an integer an [Int]; a
    float a [Number], [inf] and [nan] among them, and a number past what holds
    it the double nearest it; a date or a time a [Date_time], a [Date] or a
    [Time]. *)

val scalar : scalar -> Value.t
(** The scalar as {!value} has it. *)

val dated : string -> dated option
(** The text read as a TOML date or time is, whole; [None] where it is not one.
*)
