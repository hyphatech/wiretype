(* A program run to its end: what it wrote to its standard output, or why
   there is none. [argv] names the program first, as every caller's does. *)
let output argv =
  match Unix.open_process_args_in argv.(0) argv with
  | exception Unix.Unix_error (e, _, _) ->
      Error (argv.(0) ^ ": " ^ Unix.error_message e)
  | channel -> (
      let text = In_channel.input_all channel in
      match Unix.close_process_in channel with
      | Unix.WEXITED 0 -> Ok text
      | Unix.WEXITED _ | Unix.WSIGNALED _ | Unix.WSTOPPED _ ->
          Error (String.concat " " (Array.to_list argv) ^ " failed"))
