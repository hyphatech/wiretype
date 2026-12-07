(* A file a person keeps, read whole and printed back to the byte, then a
   value written into it: only the member that changed is changed. *)

module J = Wiretype

type server = { host : string; port : int; [@default 80] workers : int option }
[@@deriving wiretype]

type settings = { server : server } [@@deriving wiretype]

let text =
  {|# Where the server listens.
[server]
host = "0.0.0.0"  # every interface
port = 8080       # behind the proxy
|}

let () =
  match J.Toml.Document.parse text with
  | Error problems -> print_endline (J.Problem.list_to_string problems)
  | Ok doc -> (
      Printf.printf "kept to the byte: %b\n"
        (String.equal (J.Toml.Document.to_string doc) text);
      let changed =
        { server = { host = "127.0.0.1"; port = 80; workers = Some 4 } }
      in
      match J.Toml.Document.write settings_shape doc changed with
      | Ok doc -> print_string (J.Toml.Document.to_string doc)
      | Error u -> print_endline (J.Unwritable.to_string u))
