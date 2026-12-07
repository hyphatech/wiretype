module J = Wiretype

let print = function
  | Ok text -> print_endline text
  | Error u -> print_endline (J.Unwritable.to_string u)

let () =
  print
    (J.Json.encode Account.account_shape
       { id = 7; email = String.make 300 'a'; password = ""; balance = 0. });
  print (J.Json.encode J.number Float.nan);
  print (J.Json.encode J.string "\xff");
  print (J.Json.encode (J.map ~parse:String.length J.string) 3)
