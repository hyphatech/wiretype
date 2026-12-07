(** Where a problem is, as a person counts it.

    Its documents, a page for each part: [$(opam var wiretype:doc)/llms.txt]. *)

val locate : string -> Problem.t list -> Problem.t list
(** Each problem's line and column, from the offset its place holds, in the text
    it was found in: a line ends at LF, at CR LF and at a CR alone, and a column
    counts characters, not bytes. *)

val locate_from :
  string -> from:int -> line:int -> Problem.t list -> Problem.t list
(** {!locate}, for problems at [from] or past it, [from] the start of the line
    [line]: a text read a line at a time is walked once. *)
