(* The shapes' rows on the server: each row's text read by its description,
   its problems compared by place and code, and what reads back written
   again. The same file is read in the browser's runtime by test/melange,
   through the module printed from the same descriptions, so the two sides
   are held to one verdict, but where a row says the browser differs.
   The rows are read through wiretype itself, by the description in
   fixtures/rows.ml the browser's runner reads them by too; a row's
   [melange] and [melange_written] are the browser's alone. *)

module J = Wiretype
module R = Fixtures.Rows

let rows =
  lazy
    (let text =
       In_channel.with_open_bin "fixtures/shapes.json" In_channel.input_all
     in
     match J.Json.decode R.shape_rows text with
     | Ok rows -> rows
     | Error problems ->
         Alcotest.failf "shapes.json does not read: %s"
           (J.Problem.list_to_string problems))

let compare_problem (a : R.problem) (b : R.problem) =
  match String.compare a.at b.at with
  | 0 -> String.compare a.code b.code
  | c -> c

let sorted = List.sort_uniq compare_problem

let problem =
  Alcotest.testable
    (fun fmt (p : R.problem) -> Format.fprintf fmt "%s (%s)" p.at p.code)
    (fun a b -> compare_problem a b = 0)

let of_reported (p : J.Problem.t) : R.problem =
  { at = J.Problem.path p.at; code = J.Problem.code_to_string p.code }

let run (Fixtures.Shapes.P shape) (row : R.shape_row) () =
  match J.Json.decode shape row.text with
  | Error problems ->
      Alcotest.(check (list problem))
        row.text (sorted row.problems)
        (sorted (List.map of_reported problems))
  | Ok v -> (
      Alcotest.(check (list problem)) row.text (sorted row.problems) [];
      match J.Json.encode shape v with
      | Ok written ->
          Alcotest.(check string)
            ("written back: " ^ row.text)
            (Option.value row.written ~default:row.text)
            written
      | Error e ->
          Alcotest.failf "%s cannot be written back: %s" row.text
            (J.Unwritable.to_string e))

let () =
  let rows = Lazy.force rows in
  Alcotest.run "shapes"
    (List.map
       (fun (name, shape) ->
         ( name,
           List.mapi
             (fun i (row : R.shape_row) ->
               Alcotest.test_case
                 (Printf.sprintf "%d %s" i row.text)
                 `Quick (run shape row))
             (List.filter
                (fun (r : R.shape_row) -> String.equal r.shape name)
                rows) ))
       Fixtures.Shapes.all)
