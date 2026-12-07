module J = Wiretype

let () =
  match
    J.Json.encode Account.account_shape
      {
        id = 7;
        email = "ada@example.com";
        password = "hunter2";
        balance = 0.1 +. 0.2;
      }
  with
  | Ok text -> print_endline text
  | Error u -> print_endline (J.Unwritable.to_string u)
