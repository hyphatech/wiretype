module J = Wiretype

let () =
  match J.Json.decode J.Value.shape {|{"sku": "A1", "count": 2}|} with
  | Error problems -> print_endline (J.Problem.list_to_string problems)
  | Ok value -> (
      match J.Value.find "count" value with
      | Some (Int n) -> Printf.printf "count %Ld\n" n
      | Some (Number n) -> Printf.printf "count %g\n" n
      | Some
          ( Null | Bool _ | String _ | Date_time _ | Date _ | Time _ | Array _
          | Object _ )
      | None ->
          print_endline "no count")
