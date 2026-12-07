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
