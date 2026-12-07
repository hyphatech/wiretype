(* A file a person keeps by hand, read by the description its type derives:
   the same description that reads JSON, with every problem at its line; and
   written by it, as a file a person reads. *)

module J = Wiretype

type preset = {
  model : string;
  stages : int; [@min 1] [@max 8]
  budget : float option;
}
[@@deriving wiretype]

let read text =
  match J.Toml.decode preset_shape text with
  | Ok p ->
      Printf.printf "%s, %d stages, %s\n" p.model p.stages
        (match p.budget with
        | Some b -> Printf.sprintf "%g to spend" b
        | None -> "no budget")
  | Error problems -> print_endline (J.Problem.list_to_string problems)

let () =
  read
    {|model = "sonnet"
stages = 3
budget = 20  # a whole number reads as a float
|};
  read {|model = "sonnet"
stages = 12
|};
  match
    J.Toml.encode preset_shape { model = "opus"; stages = 2; budget = None }
  with
  | Ok text -> print_string text
  | Error u -> print_endline (J.Unwritable.to_string u)
