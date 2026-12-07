type sort = Null | Bool | Whole | Number | Text | List | Object

let sort = function
  | Null -> "null"
  | Bool -> "true or false"
  | Whole -> "a whole number"
  | Number -> "a number"
  | Text -> "text"
  | List -> "a list"
  | Object -> "an object"

let repeated_member = "This member is given more than once."
let too_large_to_read = "This number is too large to be read."
let could_not_read = "This could not be read."
let not_utf8 = "This is not UTF-8."

(* A path as deep as the limit is a line no log keeps -- 1.5 KB at 512,
   30 KB at 10,000 -- so it is cut to where the nesting starts, which says
   which part of a document or a value went deep, and the sentence says how
   far below. What is kept is a path from the root, to a place it has. *)
let shown = 16

let too_deep ~max_depth path =
  let below = List.length path - shown in
  if below <= 0 then
    (path, Printf.sprintf "This is nested more than %d deep." max_depth)
  else
    ( List.drop below path,
      Printf.sprintf "This is nested more than %d deep, %d %s below here."
        max_depth below
        (if below = 1 then "level" else "levels") )

let must_be expected = Printf.sprintf "This must be %s." expected

let must_be_not expected ~found =
  Printf.sprintf "This must be %s, not %s." expected found

let one_of words =
  match List.rev words with
  | [] -> "This must be one of no words at all."
  | [ w ] -> Printf.sprintf "This must be %s." w
  | last :: rest ->
      Printf.sprintf "This must be one of %s or %s."
        (String.concat ", " (List.rev rest))
        last

let either ws =
  match List.rev ws with
  | [] -> "nothing at all"
  | [ w ] -> w
  | last :: rest -> String.concat ", " (List.rev rest) ^ " or " ^ last

let sorts (a : _ Shape.any) =
  List.filter_map Fun.id
    [
      Option.map (fun _ -> sort Null) a.null;
      Option.map (fun _ -> sort Bool) a.bool;
      Option.map (fun _ -> sort Number) a.number;
      Option.map (fun _ -> sort Text) a.string;
      Option.map (fun _ -> sort List) a.array;
      Option.map (fun _ -> sort Object) a.object_;
    ]

type holder = Int | Int64 | Fraction | Float | Exactly

let past_type ~negative holder =
  let than = if negative then "smaller" else "larger" in
  let cannot what = Printf.sprintf "This is %s than %s can hold." than what in
  match holder with
  | Int -> cannot "a whole number here"
  | Int64 -> cannot "a 64-bit whole number"
  | Fraction -> cannot "a whole number written with a fraction"
  | Float -> cannot "a number"
  (* A double would round it to a neighbour: it is read exactly or not at
     all, the sign only in its code. *)
  | Exactly ->
      "A number cannot hold this whole number exactly; describe it as an int64."

let lone_low_surrogate ~at u =
  Printf.sprintf
    "This is not JSON: \\u%04X at byte %d is a low surrogate, and a high one \
     must come before it."
    u at

let not_low_surrogate ~at u =
  Printf.sprintf
    "This is not JSON: \\u%04X at byte %d is no low surrogate, and one must \
     come after a high one."
    u at

let no_text =
  "This has no text: only a number, true, false and a string are written as \
   one."

let not_whole = "This must be a whole number, not a fraction."
let cannot_read_here = "This cannot be read here."
let only_itself = "This is described only as itself, which reads nothing."

let exactly_items arity =
  Printf.sprintf "This must have exactly %d items." arity

let written_never_read = "This is written and never read."
let required = "This is required."
let case_written_never_read = "This case is written and never read."
let unknown_member = "This is not a member this object has."

(* What a writer refuses, so a value is refused in the same words whatever
   format it is written in. *)

let not_a_word w = Printf.sprintf "%S is not one of this enum's words." w
let text_not_utf8 = "This text is not UTF-8."

let name_not_text found =
  Printf.sprintf "A map's name is written as text, and this one as %s." found

let name_twice n = Printf.sprintf "The name %s is written twice." n

let null_as_none =
  "Some of this value would be written as null, which reads back as None."

let read_never_written kind =
  Printf.sprintf "This %s is read and never written." kind

let member_read_never_written = "This member is read and never written."
let not_its_union = "This case is not one of its union's."
let writes_nothing = "This is described only as itself, which writes nothing."

let too_many_problems ~max_problems =
  if max_problems = 0 then "This has problems, and none are listed."
  else
    Printf.sprintf
      "This has more problems than the %d listed, and was read no further."
      max_problems
