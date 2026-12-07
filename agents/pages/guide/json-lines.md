# JSON Lines

Read and write JSON Lines, each line on its own, so a torn line hides no other.

A journal, a log or a stream of records is JSON Lines: one JSON value a
line. `Wiretype.Json.decode_lines` reads each line on its own by one
description, so a line torn as it was written, or wrong, hides no other.
`Wiretype.Json.encode_line` writes one value and its newline.

```ocaml
val decode_lines :
  ?max_depth:int -> ?max_problems:int -> 'a t -> string -> ('a, Problem.t list) result list
val encode_line : 'a t -> 'a -> (string, Unwritable.t) result
```

```ocaml title="json_lines.ml"
(* A journal of JSON Lines, a line torn as it was written: every other line
   is read, and the torn one is said at its line. *)

module J = Wiretype

type entry = { at : int; event : string } [@@deriving wiretype]

let journal =
  {|{"at": 1, "event": "started"}
{"at": 2, "event":
{"at": 3, "event": "stopped"}
|}

let () =
  List.iter
    (function
      | Ok e -> Printf.printf "%d %s\n" e.at e.event
      | Error problems -> print_endline (J.Problem.list_to_string problems))
    (J.Json.decode_lines entry_shape journal);
  match J.Json.encode_line entry_shape { at = 4; event = "restarted" } with
  | Ok line -> print_string line
  | Error u -> print_endline (J.Unwritable.to_string u)
```

```text
1 started
2:19: event: This is not JSON: a value was expected at byte 48, and the end of the line was found. (syntax)
3 stopped
{"at":4,"event":"restarted"}
```

## Reading

There is an answer for each line that holds a value, in order: the value,
or that line's problems, found as `decode` finds a document's. A line ends
at LF, and CR LF ends one too. The last line needs no newline. A line of
nothing but spaces holds no value and is skipped, as ndjson allows.

Each problem's place is in the whole text: its line, its column, and its
byte, the sentence's too, counted as every place in wiretype is counted, so
a CR alone inside a line ends one. `max_depth` and `max_problems` are for
each line, as for one document.

## Writing

`encode_line` is `encode`, minified, and a newline: JSON writes a newline
inside text as `\n`, so the value is one line. It refuses what `encode`
refuses. A program appends each line to its journal as it goes.
