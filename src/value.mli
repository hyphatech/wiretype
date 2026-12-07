(** Any JSON value: what reads what nobody described.

    Its documents, a page for each part: [$(opam var wiretype:doc)/llms.txt].

    A number written as a whole number -- no fraction, no exponent -- that 64
    bits hold is an [Int], read from its digits, so no digit is lost past
    2{^ 53}; any other is a [Number], a double, as I-JSON's (RFC 7493) are, and
    so is [-0], which an integer would read as [0]. An object's members are in
    the order the document has them.

    A [Date_time], a [Date] and a [Time] are what TOML writes as one, read as
    written, each part kept. JSON has none: it writes each as a string of its
    RFC 3339 text, which reads back as a [String], and which a description --
    {!Wiretype.instant}, {!Wiretype.date} -- reads as it reads that text. *)

(** A calendar date, RFC 3339's [full-date]: one the proleptic Gregorian
    calendar has, in the years 0000 to 9999. *)
module Date : sig
  type t = private { year : int; month : int; day : int }

  val v : year:int -> month:int -> day:int -> t option
  (** [None] for a date the calendar does not have: a 30 February, a 29 February
      outside a leap year, a month past 12, a year past 9999. *)

  val equal : t -> t -> bool
end

(** A time of day, RFC 3339's [partial-time]: to the nanosecond, past which a
    fraction is dropped, as TOML allows. *)
module Time : sig
  type t = private { hour : int; minute : int; second : int; nanosecond : int }

  val v : hour:int -> minute:int -> second:int -> nanosecond:int -> t option
  (** [None] outside a clock's: an hour past 23, a minute past 59, a second past
      60 -- a leap second, which RFC 3339's grammar allows -- or a nanosecond
      past 999,999,999. *)

  val equal : t -> t -> bool
end

(** A date and a time of day, with the offset from UTC written beside them or
    none: TOML's offset and local date-times. *)
module Date_time : sig
  type t = private { date : Date.t; time : Time.t; offset_minutes : int option }

  val v : date:Date.t -> time:Time.t -> offset_minutes:int option -> t option
  (** [offset_minutes] east of UTC, [Some 0] for [Z]; [None] is a local
      date-time, of no place. [None] for an offset past 23 hours 59. *)

  val equal : t -> t -> bool
  (** As written: one instant at two offsets is two date-times. *)
end

type t =
  | Null
  | Bool of bool
  | Int of int64
  | Number of float
  | String of string
  | Date_time of Date_time.t
  | Date of Date.t
  | Time of Time.t
  | Array of t list
  | Object of (string * t) list

val equal : t -> t -> bool
(** Structural, members in order; numbers by value, so [Int 1L] is [Number 1.]
    -- the same number, written two ways -- and an [Int] is a [Number] only
    where the double is that integer exactly; two doubles by [Float.equal]; a
    date or a time is never its text, a [String]. *)

val find : string -> t -> t option
(** The member of that name, if this is an object that has one. *)

val write : Buffer.t -> t -> unit
(** Minified, in the spellings {!Wiretype.Json.encode} writes, but checked for
    none of what it checks: a number that is not finite is written [null], and
    text that is not UTF-8, a member given twice and nesting of any depth are
    written as they are, which a reader may then refuse. {!Wiretype.Json.encode}
    with {!Wiretype.Value.shape} writes only what {!Wiretype.Json.decode} reads.
*)

val to_string : t -> string
val pp : Format.formatter -> t -> unit
