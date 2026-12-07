(* The shared rows in the browser's runtime: each row's text read by the
   printed module, its problems compared by place and code with what the
   server lists, and what reads back written again, but where a row says the
   browser differs. Run by Bun over the two files named on its command
   line: the shapes' rows and the kinds' rows. *)

external read_file : string -> string -> string = "readFileSync"
[@@mel.module "node:fs"]

external argv : string array = "argv" [@@mel.scope "process"]
external exit : int -> unit = "exit" [@@mel.scope "process"]

let failures = ref 0

let fail text what expected found =
  incr failures;
  Js.log
    ("FAIL " ^ text ^ "\n  " ^ what ^ "\n  expected: " ^ expected
   ^ "\n  found:    " ^ found)

(* A row's problems, by place and code. *)
let listed (ps : Printed.row_problem array option) =
  List.map
    (fun (p : Printed.row_problem) -> (p.at, p.code))
    (Array.to_list (Option.value ps ~default:[||]))

let compare_problem (a, c) (b, d) =
  match String.compare a b with 0 -> String.compare c d | n -> n

let sorted ps = List.sort_uniq compare_problem ps
let same a b = List.equal (fun p q -> compare_problem p q = 0) a b

let show ps =
  "["
  ^ String.concat ", " (List.map (fun (at, code) -> at ^ " (" ^ code ^ ")") ps)
  ^ "]"

let of_reported (p : Printed.Problem.t) =
  (p.at, Printed.Problem.code_to_string p.code)

(* Each component as the rows name it: read from text, then written back. *)
let through decode encode text =
  match decode text with Ok v -> encode v | Error ps -> Error ps

let components :
    (string * (string -> (string, Printed.Problem.t list) result)) list =
  Printed.
    [
      ("OrderLine", through decode_order_line encode_order_line);
      ("OrderLineInput", through decode_order_line_input encode_order_line_input);
      ("Settings", through decode_settings encode_settings);
      ("Shape", through decode_shape encode_shape);
      ("Tree", through decode_tree encode_tree);
      ("Box", through decode_box encode_box);
      ("Either", through decode_either encode_either);
      ("Account", through decode_account encode_account);
      ("AccountInput", through decode_account_input encode_account_input);
      ("Answer", through decode_answer encode_answer);
      ("Scores", through decode_scores encode_scores);
      ("Pair", through decode_pair encode_pair);
      ("Maybe", through decode_maybe encode_maybe);
      ("Spots", through decode_spots encode_spots);
      ("MaybeSpot", through decode_maybe_spot encode_maybe_spot);
      ("Anything", through decode_anything encode_anything);
      ("Words", through decode_words encode_words);
      ("Instant", through decode_instant encode_instant);
      ("Date", through decode_date encode_date);
      ("Duration", through decode_duration encode_duration);
      ("Uuid", through decode_uuid encode_uuid);
      ("UuidV7", through decode_uuid_v7 encode_uuid_v7);
      ("Base64", through decode_base64 encode_base64);
      ("Base64url", through decode_base64url encode_base64url);
      ("Uri", through decode_uri encode_uri);
      ("Ipv4", through decode_ipv4 encode_ipv4);
      ("Ipv6", through decode_ipv6 encode_ipv6);
      ("Inherited", through decode_inherited encode_inherited);
      ("Counts", through decode_counts encode_counts);
      ("Awkward", through decode_awkward encode_awkward);
      ("Step", through decode_step encode_step);
    ]

let component name =
  match List.assoc_opt name components with
  | Some f -> f
  | None ->
      Js.log ("No component is named " ^ name);
      exit 2;
      fun _ -> Error []

(* A row's text is what the server reads, a request: the browser reads it
   by the component's request shape, [<Name>Input], where the two differ.
   What the server writes back, an answer, the browser reads by the
   component itself, and writes again as it is. *)
let shape_row (row : Printed.shape_row) =
  let shape = row.shape and text = row.text in
  let expected =
    match row.melange with
    | Some _ -> listed row.melange
    | None -> listed row.problems
  in
  let answer = Option.value row.written ~default:text in
  let written = Option.value row.melange_written ~default:answer in
  let request =
    match List.assoc_opt (shape ^ "Input") components with
    | Some f -> f
    | None -> component shape
  in
  (match request text with
  | Error ps ->
      let found = sorted (List.map of_reported ps) in
      if not (same found (sorted expected)) then
        fail
          (shape ^ " " ^ text)
          "problems"
          (show (sorted expected))
          (show found)
  | Ok back ->
      if not (List.is_empty expected) then
        fail (shape ^ " " ^ text) "problems" (show (sorted expected)) "[]"
      else if not (String.equal back written) then
        fail (shape ^ " " ^ text) "written back" written back);
  if List.is_empty expected then
    match component shape answer with
    | Error ps ->
        fail
          (shape ^ " " ^ answer)
          "the answer read" "[]"
          (show (sorted (List.map of_reported ps)))
    | Ok once -> (
        match component shape once with
        | Ok twice when String.equal once twice -> ()
        | Ok twice -> fail (shape ^ " " ^ answer) "written twice" once twice
        | Error ps ->
            fail
              (shape ^ " " ^ once)
              "the answer read again" "[]"
              (show (sorted (List.map of_reported ps))))

(* The kinds' rows name each kind as test_wiretype does. *)
let kind_component = function
  | "instant" -> "Instant"
  | "date" -> "Date"
  | "duration" -> "Duration"
  | "uuid" -> "Uuid"
  | "uuid v7" -> "UuidV7"
  | "base64" -> "Base64"
  | "base64url" -> "Base64url"
  | "uri" -> "Uri"
  | "ipv4" -> "Ipv4"
  | "ipv6" -> "Ipv6"
  | other -> other

let kind_row kind (row : Printed.kind_row) =
  let text = row.text in
  (* The printed module decides as the server does, but where the row says
     otherwise; a row whose browser verdict is the runtime's to decide --
     [zod] null, a Punycode label -- is not held to one here either. *)
  let expected =
    match (row.melange, Option.map Js.Json.classify row.zod) with
    | Some m, _ -> Some m
    | None, Some JSONNull -> None
    | None, _ -> Some row.server
  in
  match expected with
  | None -> ()
  | Some expected ->
      let verdict =
        Result.is_ok
          (component (kind_component kind)
             (Js.Json.stringify (Js.Json.string text)))
      in
      if not (Bool.equal verdict expected) then
        fail
          (kind ^ " " ^ text)
          "verdict" (string_of_bool expected) (string_of_bool verdict)

(* The schemas built by hand, which no description of the server's is: an
   integer's exclusive bounds, and the first of two alternatives of one sort
   that reads a value. *)
let by_hand () =
  let codes = function
    | Ok _ -> "[]"
    | Error ps -> show (List.map of_reported ps)
  in
  let expect text what expected found =
    if not (String.equal expected found) then fail text what expected found
  in
  List.iter
    (fun (text, expected) ->
      expect ("Banded " ^ text) "problems" expected
        (codes (Printed.decode_banded text)))
    [
      ("0", "[ (too_small)]"); ("1", "[]"); ("9", "[]"); ("10", "[ (too_large)]");
    ];
  let arm text =
    match (Printed.decode_twice text : (Printed.twice, _) result) with
    | Ok (Number _) -> "the first"
    | Ok (Number_2 _) -> "the second"
    | Error ps -> show (List.map of_reported ps)
  in
  expect "Twice 3" "read by" "the first" (arm "3");
  expect "Twice 7" "read by" "the second" (arm "7");
  expect "Twice 7.5" "read by" "the second" (arm "7.5");
  expect "Twice \"a\"" "read by" "[ (unexpected_type)]" (arm "\"a\"")

let () =
  by_hand ();
  let read name decode =
    match decode (read_file name "utf8") with
    | Ok rows -> rows
    | Error ps ->
        Js.log (name ^ " does not read: " ^ show (List.map of_reported ps));
        exit 2;
        raise Exit
  in
  let rows = read argv.(2) Printed.decode_shape_rows in
  let kinds = read argv.(3) Printed.decode_kind_rows in
  Array.iter shape_row rows;
  Array.iter (fun (kind, rows) -> Array.iter (kind_row kind) rows) kinds;
  Js.log
    (string_of_int (Array.length rows)
    ^ " shape rows and the kinds' rows, " ^ string_of_int !failures ^ " failing"
    );
  if !failures > 0 then exit 1
