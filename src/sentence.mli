(** What a reader says of a problem, and a writer of what it refuses, the same
    sentence whatever the format: JSON's reader, the tree walk TOML is read by
    and both writers say each from here, so a document or a value refused in
    either format is refused in the same words.

    Its documents, a page for each part: [$(opam var wiretype:doc)/llms.txt]. *)

(** The sorts of value both formats share, as a sentence names one. *)
type sort = Null | Bool | Whole | Number | Text | List | Object

val sort : sort -> string
(** ["a whole number"], ["text"]. *)

val repeated_member : string
val too_large_to_read : string
val could_not_read : string
val not_utf8 : string

val too_deep : max_depth:int -> 'a list -> 'a list * string
(** Of a place nested past [max_depth]: its path, innermost first, cut to the 16
    segments nearest the root, where the nesting starts, and a sentence that
    says how far below the cut it went. A reader and a writer both cut here, so
    each says a depth alike. *)

val must_be : string -> string
(** ["This must be <expected>."] *)

val must_be_not : string -> found:string -> string
(** ["This must be <expected>, not <found>."] *)

val one_of : string list -> string
(** One of these words, each as written. *)

val either : string list -> string
(** ["a, b or c"]. *)

val sorts : 'a Shape.any -> string list
(** The sorts a value of several sorts may be, in a fixed order. *)

(** What a number is past: an [int], an [int64], a whole number read from a
    fraction, which is past 2^53, or a double. *)
type holder =
  | Int
  | Int64
  | Fraction
  | Float
  | Exactly
      (** a number, for a whole number written as digits alone that no double is
          exactly *)

val past_type : negative:bool -> holder -> string
(** Smaller, or larger, than what can hold it. *)

val lone_low_surrogate : at:int -> int -> string
(** Of the escape at byte [at], a low surrogate no high one is before. *)

val not_low_surrogate : at:int -> int -> string
(** Of the escape at byte [at], after a high surrogate, which is no low one. *)

val no_text : string
(** Of a value [to_text] refuses: null, a list, an object. *)

val not_whole : string
val cannot_read_here : string
val only_itself : string
val exactly_items : int -> string
val written_never_read : string
val required : string
val case_written_never_read : string
val unknown_member : string

(** What a writer refuses. *)

val not_a_word : string -> string
val text_not_utf8 : string
val name_not_text : string -> string
val name_twice : string -> string
val null_as_none : string
val read_never_written : string -> string
val member_read_never_written : string
val not_its_union : string
val writes_nothing : string

val too_many_problems : max_problems:int -> string
(** That reading stopped past [max_problems]. *)
