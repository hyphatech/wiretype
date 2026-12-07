(* wiretype: TOML.

   The parser's rows are toml-test's, kept in toml-test/ (toml-lang/toml-test
   v2.2.0, its tests directory, the files its files-toml-1.1.0 lists, MIT):
   every valid file is read to the value its JSON says and printed back to
   its bytes, and every invalid file is refused. *)

module J = Wiretype
module P = J.Problem
module V = J.Value
module D = J.Toml.Document

let read file = In_channel.with_open_bin file In_channel.input_all

(* ------------------------------------------------------------------ *)
(* toml-test *)

(* toml-test's own comparison: a table's members in any order, a float by
   its value with NaN equal to NaN, a date-time as the instant it is, and
   the rest as text. *)
let instant text =
  match Ptime.of_rfc3339 ~strict:false text with
  | Ok (t, _, _) -> Some (Ptime.truncate ~frac_s:9 t)
  | Error _ -> None

let written v =
  let s = V.to_string v in
  String.sub s 1 (String.length s - 2)

let rec matches (expected : V.t) (found : V.t) =
  match (expected, found) with
  | V.Object [ ("type", V.String kind); ("value", V.String text) ], _
  | V.Object [ ("value", V.String text); ("type", V.String kind) ], _ ->
      scalar kind text found
  | V.Object want, V.Object have ->
      List.length want = List.length have
      && List.for_all
           (fun (name, w) ->
             match List.assoc_opt name have with
             | Some h -> matches w h
             | None -> false)
           want
  | V.Array want, V.Array have ->
      List.length want = List.length have && List.for_all2 matches want have
  | _ -> false

and scalar kind text found =
  match (kind, found) with
  | "string", V.String s -> String.equal s text
  | "integer", V.Int n -> (
      match Int64.of_string_opt text with
      | Some m -> Int64.equal n m
      | None -> false)
  | "float", V.Number f -> (
      match float_of_string_opt text with
      | Some g -> (Float.is_nan f && Float.is_nan g) || Float.equal f g
      | None -> false)
  | "bool", V.Bool b -> String.equal text (string_of_bool b)
  | "datetime", V.Date_time ({ offset_minutes = Some _; _ } as t) ->
      Option.equal Ptime.equal (instant text)
        (instant (written (V.Date_time t)))
  | "datetime-local", V.Date_time ({ offset_minutes = None; _ } as t) ->
      Option.equal Ptime.equal
        (instant (text ^ "Z"))
        (instant (written (V.Date_time t) ^ "Z"))
  | "date-local", V.Date d ->
      Option.equal Ptime.equal
        (instant (text ^ "T00:00:00Z"))
        (instant (written (V.Date d) ^ "T00:00:00Z"))
  | "time-local", V.Time t ->
      Option.equal Ptime.equal
        (instant ("1970-01-01T" ^ text ^ "Z"))
        (instant ("1970-01-01T" ^ written (V.Time t) ^ "Z"))
  | _ -> false

let listed =
  read "toml-test/files-toml-1.1.0"
  |> String.split_on_char '\n'
  |> List.filter (fun f -> Filename.check_suffix f ".toml")

(* A document as any value, as a description of any value reads it. *)
let any text =
  match J.Toml.decode J.Value.shape text with
  | Ok v -> v
  | Error ps -> V.String ("unread: " ^ P.list_to_string ps)

(* Each file's failure, or none: one list, so a run names every file that
   fails at once. *)
let verdict file =
  let text = read ("toml-test/" ^ file) in
  let valid = String.starts_with ~prefix:"valid/" file in
  match (D.parse text, valid) with
  | Error _, false -> None
  | Ok _, false -> Some (file ^ ": read, and must be refused")
  | Error ps, true -> Some (file ^ ": " ^ P.list_to_string ps)
  | Ok doc, true -> (
      let expected =
        J.Json.decode J.Value.shape
          (read ("toml-test/" ^ Filename.chop_suffix file ".toml" ^ ".json"))
      in
      match expected with
      | Error _ -> Some (file ^ ": its JSON is unread")
      | Ok expected ->
          let read = any text in
          if not (matches expected read) then
            Some (file ^ ": read as " ^ V.to_string read)
          else if not (String.equal (D.to_string doc) text) then
            Some (file ^ ": printed back otherwise")
          else None)

let suite () =
  Alcotest.(check int) "every listed file is here" 681 (List.length listed);
  Alcotest.(check (list string))
    "every valid file read and printed back, every invalid one refused" []
    (List.filter_map verdict listed)

(* ------------------------------------------------------------------ *)
(* Problems, at their places *)

let problems text =
  match D.parse text with
  | Ok _ -> [ "read" ]
  | Error ps -> List.map P.to_string ps

let refusals () =
  List.iter
    (fun (name, text, expected) ->
      Alcotest.(check (list string)) name expected (problems text))
    [
      ( "a key given twice, at the second",
        "a = 1\nb = 2\na = 3\n",
        [ "3:1: a: This key is given more than once. (repeated_member)" ] );
      ( "a quoted key is the bare one",
        "spelling = 1\n\"spelling\" = 2\n",
        [ "2:1: spelling: This key is given more than once. (repeated_member)" ]
      );
      ( "a table given twice, at its name",
        "[fruit]\napple = 1\n\n[fruit]\norange = 2\n",
        [ "4:2: fruit: This table is given more than once. (repeated_member)" ]
      );
      ( "a value made a table",
        "fruit.apple = 1\nfruit.apple.smooth = true\n",
        [
          "2:7: fruit.apple: This is a value, and cannot be a table too. \
           (repeated_member)";
        ] );
      ( "an inline table added to",
        "[product]\ntype = { name = \"Nail\" }\ntype.edible = false\n",
        [
          "3:1: product.type: This inline table is whole, and cannot be added \
           to. (repeated_member)";
        ] );
      ( "the guide's",
        "[server]\nport = 8080\nport = 8081\n",
        [
          "3:1: server.port: This key is given more than once. \
           (repeated_member)";
        ] );
      ( "every repeat listed",
        "a = 1\na = 2\nb = 1\nb = 2\n",
        [
          "2:1: a: This key is given more than once. (repeated_member)";
          "4:1: b: This key is given more than once. (repeated_member)";
        ] );
      ( "text that is not TOML, alone, where it is",
        "a = 1\nb = \nc = 1\nc = 2\n",
        [
          "2:5: b: This is not TOML: a value was expected, and the end of the \
           line was found. (syntax)";
        ] );
      ( "an integer past 64 bits",
        "n = 9_223_372_036_854_775_808\n",
        [
          "1:5: n: This is larger than a 64-bit whole number can hold. \
           (too_large)";
        ] );
      ( "and below",
        "[t]\nn = -9223372036854775809\n",
        [
          "2:5: t.n: This is smaller than a 64-bit whole number can hold. \
           (too_small)";
        ] );
      ( "a date the calendar does not have",
        "d = 2026-02-30\n",
        [
          "1:5: d: This is not TOML: 2026-02-30 is no date the calendar has. \
           (syntax)";
        ] );
      ( "text that is not UTF-8, at its byte",
        "a = \"\xc3\x28\"\n",
        [ "1:6: the document: This is not TOML: it is not UTF-8. (syntax)" ] );
      ( "nested past the limit",
        "a = " ^ String.make 600 '[',
        [
          "1:516: a"
          ^ String.concat "" (List.init 15 (fun _ -> "[0]"))
          ^ ": This is nested more than 512 deep, 496 levels below here. \
             (too_deep)";
        ] );
    ]

(* ------------------------------------------------------------------ *)
(* The same verdict: one description, one document in each format, and
   the same value or the same problems -- each at its path, in the same
   words; the places differ, since the texts do. *)

type owner = { name : string }

type server = {
  host : string;
  port : int;
  tags : string list;
  ratio : float;
  owner : owner option;
  started : Ptime.t option;
  day : (int * int * int) option;
}

let owner =
  J.Object.map (fun name -> { name })
  |> J.Object.mem "name" J.string ~enc:(fun o -> o.name)
  |> J.Object.finish

let server_map () =
  J.Object.map (fun host port tags ratio owner started day ->
      { host; port; tags; ratio; owner; started; day })
  |> J.Object.mem "host" J.string ~enc:(fun s -> s.host)
  |> J.Object.mem "port" (J.int_bounded ~min:1 ~max:65535 ()) ~enc:(fun s ->
      s.port)
  |> J.Object.mem "tags" (J.list ~max_items:2 J.string) ~absent:[]
       ~enc:(fun s -> s.tags)
  |> J.Object.mem "ratio" J.number ~absent:1. ~enc:(fun s -> s.ratio)
  |> J.Object.opt_mem "owner" owner ~enc:(fun s -> s.owner)
  |> J.Object.opt_mem "started" J.instant ~enc:(fun s -> s.started)
  |> J.Object.opt_mem "day" J.date ~enc:(fun s -> s.day)

let server = server_map () |> J.Object.finish
let strict = server_map () |> J.Object.error_unknown |> J.Object.finish

type figure = Circle of float | Square of float

let circle =
  J.Object.Case.map "circle"
    (J.Object.map Fun.id
    |> J.Object.mem "radius" J.number ~enc:Fun.id
    |> J.Object.finish)
    ~dec:(fun r -> Circle r)

let square =
  J.Object.Case.map "square"
    (J.Object.map Fun.id
    |> J.Object.mem "side" J.number ~enc:Fun.id
    |> J.Object.finish)
    ~dec:(fun s -> Square s)

let figure =
  J.Object.map Fun.id
  |> J.Object.case_mem "type" J.string ~enc:Fun.id
       ~enc_case:(function
         | Circle r -> J.Object.Case.value circle r
         | Square s -> J.Object.Case.value square s)
       [ J.Object.Case.make circle; J.Object.Case.make square ]
  |> J.Object.finish

let held name shape =
  J.Object.map Fun.id |> J.Object.mem name shape ~enc:Fun.id |> J.Object.finish

(* Each format's answer, said alike: the value as JSON writes it, or each
   problem's path, code and sentence. *)
let answer shape = function
  | Ok v -> (
      match J.Json.encode shape v with
      | Ok s -> s
      | Error u -> "unwritable: " ^ J.Unwritable.to_string u)
  | Error ps ->
      String.concat "; "
        (List.map (fun (p : P.t) -> P.to_string { p with place = None }) ps)

type row = Row : string * 'a J.t * string * string -> row

let rows =
  [
    Row
      ( "an object",
        server,
        {|{"host": "a", "port": 80}|},
        "host = \"a\"\nport = 80\n" );
    Row
      ( "what is missing after what is wrong",
        server,
        {|{"port": 70000}|},
        "port = 70000\n" );
    Row
      ( "values of the wrong sort",
        server,
        {|{"host": 1, "port": "x", "tags": "t"}|},
        "host = 1\nport = \"x\"\ntags = \"t\"\n" );
    Row
      ( "a list past its bound",
        server,
        {|{"host": "a", "port": 1, "tags": ["p", "q", "r"]}|},
        "host = \"a\"\nport = 1\ntags = [\"p\", \"q\", \"r\"]\n" );
    Row
      ( "a number written as an integer",
        server,
        {|{"host": "a", "port": 1, "ratio": 2}|},
        "host = \"a\"\nport = 1\nratio = 2\n" );
    Row
      ( "a whole number written with a fraction",
        server,
        {|{"host": "a", "port": 80.0}|},
        "host = \"a\"\nport = 80.0\n" );
    Row
      ( "and one that is not whole",
        server,
        {|{"host": "a", "port": 80.5}|},
        "host = \"a\"\nport = 80.5\n" );
    Row
      ( "an unknown member skipped",
        server,
        {|{"host": "a", "port": 1, "extra": [1]}|},
        "host = \"a\"\nport = 1\nextra = [1]\n" );
    Row
      ( "and refused",
        strict,
        {|{"host": "a", "extra": 1, "port": 1}|},
        "host = \"a\"\nextra = 1\nport = 1\n" );
    Row
      ( "an object inside, under its header",
        server,
        {|{"host": "a", "port": 1, "owner": {"nom": "x"}}|},
        "host = \"a\"\nport = 1\n[owner]\nnom = \"x\"\n" );
    Row
      ( "an instant and a date",
        server,
        {|{"host": "a", "port": 1, "started": "2026-12-04T09:30:00.5+01:00", "day": "2026-12-04"}|},
        "host = \"a\"\n\
         port = 1\n\
         started = 2026-12-04T09:30:00.5+01:00\n\
         day = 2026-12-04\n" );
    Row
      ( "a union",
        figure,
        {|{"type": "circle", "radius": 2}|},
        "type = \"circle\"\nradius = 2\n" );
    Row
      ( "its tag last",
        figure,
        {|{"side": 3, "type": "square"}|},
        "side = 3\ntype = \"square\"\n" );
    Row
      ( "a tag no case has",
        figure,
        {|{"type": "hexagon"}|},
        "type = \"hexagon\"\n" );
    Row ("no tag", figure, {|{"radius": 1}|}, "radius = 1\n");
    Row
      ( "a case's member wrong",
        figure,
        {|{"type": "circle", "radius": "big"}|},
        "type = \"circle\"\nradius = \"big\"\n" );
    Row
      ( "a map",
        held "scores" (J.dict ~key:J.string ~value:J.int ()),
        {|{"scores": {"ada": 3, "alan": "x"}}|},
        "[scores]\nada = 3\nalan = \"x\"\n" );
    Row
      ( "a map's keys read by their description",
        held "seen" (J.dict ~key:(J.uuid ()) ~value:J.bool ()),
        {|{"seen": {"zz": true, "01890a5d-ac96-7a3b-9e5a-5f1c2c7a2b3c": false}}|},
        "seen.zz = true\nseen.01890a5d-ac96-7a3b-9e5a-5f1c2c7a2b3c = false\n" );
    Row
      ( "a map's keys read as text, a date among them",
        held "days" (J.dict ~key:J.date ~value:J.int ()),
        {|{"days": {"2026-12-04": 1, "2026-13-01": 2}}|},
        "[days]\n2026-12-04 = 1\n2026-13-01 = 2\n" );
    Row
      ( "and an instant",
        held "at" (J.dict ~key:J.instant ~value:J.int ()),
        {|{"at": {"2026-12-04T08:30:00Z": 1}}|},
        "[at]\n\"2026-12-04T08:30:00Z\" = 1\n" );
    Row
      ( "a tuple",
        held "pair" (J.tuple2 J.string J.int),
        {|{"pair": ["a", 1]}|},
        "pair = [\"a\", 1]\n" );
    Row
      ( "of another length",
        held "pair" (J.tuple2 J.string J.int),
        {|{"pair": ["a", 1, 2]}|},
        "pair = [\"a\", 1, 2]\n" );
    Row
      ( "an enum",
        held "level"
          (J.enum
             (function `Debug -> "debug" | `Info -> "info")
             [ `Debug; `Info ]),
        {|{"level": "warn"}|},
        "level = \"warn\"\n" );
    Row
      ( "an integer past OCaml's",
        held "n" J.int,
        {|{"n": 9223372036854775807}|},
        "n = 9223372036854775807\n" );
    Row
      ( "and within 64 bits",
        held "n" J.int64,
        {|{"n": -9223372036854775808}|},
        "n = -9223372036854775808\n" );
    Row
      ( "an integer past 64 bits, in the same words",
        held "n" J.int64,
        {|{"n": 9223372036854775808}|},
        "n = 9223372036854775808\n" );
    Row
      ( "and below",
        held "n" J.int64,
        {|{"n": -9223372036854775809}|},
        "n = -9223372036854775809\n" );
    Row
      ( "an integer past 2^53 as a number, refused in both",
        held "n" J.number,
        {|{"n": 9007199254740993}|},
        "n = 9007199254740993\n" );
    Row
      ( "and one past 2^53 a double is exactly, read in both",
        held "n" J.number,
        {|{"n": 9007199254740994}|},
        "n = 9007199254740994\n" );
    Row
      ( "and one below, refused in both as too small",
        held "n" J.number,
        {|{"n": -9007199254740993}|},
        "n = -9007199254740993\n" );
    Row
      ( "and with a fraction, the double nearest it in both",
        held "n" J.number,
        {|{"n": 9007199254740993.0}|},
        "n = 9007199254740993.0\n" );
    Row
      ( "and the least of them a number, which a double is exactly",
        held "n" J.number,
        {|{"n": -9223372036854775808}|},
        "n = -9223372036854775808\n" );
    Row
      ( "an integer past 64 bits, as a whole number here",
        held "n" J.int,
        {|{"n": 9223372036854775808}|},
        "n = 9223372036854775808\n" );
    Row
      ( "a float past a double, as a number",
        held "n" J.number,
        {|{"n": 1e400}|},
        "n = 1e400\n" );
    Row ("and below", held "n" J.number, {|{"n": -1e400}|}, "n = -1e400\n");
    Row
      ("and as a whole number", held "n" J.int, {|{"n": 1e400}|}, "n = 1e400\n");
    Row
      ("and as a 64-bit one", held "n" J.int64, {|{"n": 1e400}|}, "n = 1e400\n");
    Row
      ( "and where text is wanted",
        held "n" J.string,
        {|{"n": 1e400}|},
        "n = 1e400\n" );
    Row
      ( "and as any value, beside another",
        J.Value.shape,
        {|{"a": [1e400], "b": -1e400}|},
        "a = [1e400]\nb = -1e400\n" );
    Row
      ( "a list of objects, as an array of tables",
        held "owners" (J.list owner),
        {|{"owners": [{"name": "a"}, {}]}|},
        "[[owners]]\nname = \"a\"\n[[owners]]\n" );
    Row
      ( "nested past the limit",
        J.Value.shape,
        {|{"a": |} ^ String.make 600 '[',
        "a = " ^ String.make 600 '[' );
    Row
      ( "and by tables",
        J.Value.shape,
        String.concat "" (List.init 600 (fun _ -> {|{"t": |})),
        "[" ^ String.concat "." (List.init 600 (fun _ -> "t")) ^ "]\n" );
    Row
      ( "any value",
        J.Value.shape,
        {|{"a": 1, "b": [true, "x", 1.5], "c": {"d": {}}}|},
        "a = 1\nb = [true, \"x\", 1.5]\n[c.d]\n" );
  ]

(* Nesting against a limit given: the document's own table is as deep as
   JSON's top object, and a dotted key's tables are as deep as its value's. *)
let limited_rows =
  [
    ("the document itself, at a limit of 0", 0, "{}", "");
    ("and with a member", 0, {|{"a": 1}|}, "a = 1\n");
    ( "a dotted key's tables, before its value",
      1,
      {|{"a": {"b": [1]}}|},
      "a.b = [1]\n" );
    ( "and an inline table its value",
      2,
      {|{"a": {"b": {"c": {}}}}|},
      "a.b.c = {}\n" );
    ( "and inside an inline table",
      2,
      {|{"t": {"a": {"b": [1]}}}|},
      "t = { a.b = [1] }\n" );
  ]

(* Any 64-bit integer read as a number: read in both or refused in both, in
   the same words. *)
let same_number =
  QCheck.Test.make ~name:"an integer as a number, the same verdict in both"
    ~count:2000
    QCheck.(
      oneof
        [
          int64;
          map
            (fun n -> Int64.add 9007199254740992L (Int64.of_int n))
            (int_range (-1000) 1000);
          map
            (fun n -> Int64.sub (-9007199254740992L) (Int64.of_int n))
            (int_range (-1000) 1000);
        ])
    (fun n ->
      let shape = held "n" J.number and digits = Int64.to_string n in
      String.equal
        (answer shape (J.Json.decode shape ({|{"n": |} ^ digits ^ "}")))
        (answer shape (J.Toml.decode shape ("n = " ^ digits ^ "\n"))))

let same_verdict () =
  List.iter
    (fun (Row (name, shape, json, toml)) ->
      Alcotest.(check string)
        name
        (answer shape (J.Json.decode shape json))
        (answer shape (J.Toml.decode shape toml)))
    rows;
  let shape = J.Value.shape in
  List.iter
    (fun (name, max_depth, json, toml) ->
      Alcotest.(check string)
        name
        (answer shape (J.Json.decode ~max_depth shape json))
        (answer shape (J.Toml.decode ~max_depth shape toml)))
    limited_rows

(* What is TOML's own, read by a description: each answer as the value JSON
   writes, or each problem with its place. *)
let placed shape text =
  match J.Toml.decode shape text with
  | Ok v -> (
      match J.Json.encode shape v with
      | Ok s -> s
      | Error u -> "unwritable: " ^ J.Unwritable.to_string u)
  | Error ps -> String.concat "; " (List.map P.to_string ps)

type toml_row = Toml_row : string * 'a J.t * string * string -> toml_row

let toml_rows =
  let n shape = held "n" shape in
  [
    Toml_row
      ( "an integer past 64 bits, which TOML refuses, as a number",
        n J.number,
        "n = 0x1_0000_0000_0000_0000\n",
        "1:5: n: This is larger than a 64-bit whole number can hold. \
         (too_large)" );
    Toml_row
      ( "a value's problem at the value",
        server,
        "host = \"a\"\nport = 70000\n",
        "2:8: port: This must be at most 65535. (too_large)" );
    Toml_row
      ( "a missing member at its table's name, the document's at its start",
        held "server" server,
        "[server]\nport = 1\n",
        "1:2: server.host: This is required. (required)" );
    Toml_row
      ( "and at the start of the document",
        server,
        "# nothing\n",
        "1:1: host: This is required. (required); 1:1: port: This is required. \
         (required)" );
    Toml_row
      ( "an unknown member at its key",
        strict,
        "host = \"a\"\nport = 1\n  extra = 2\n",
        "3:3: extra: This is not a member this object has. (unknown_member)" );
    Toml_row
      ( "an element of an array of tables at its header",
        held "owners" (J.list owner),
        "[[owners]]\nname = \"a\"\n\n[[owners]]\n",
        "4:3: owners[1].name: This is required. (required)" );
    Toml_row
      ( "a list's count at its bracket",
        server,
        "host = \"a\"\nport = 1\ntags = [\"p\", \"q\", \"r\"]\n",
        "3:8: tags: This must have at most 2 items. (too_many)" );
    Toml_row
      ( "a map's key at the key",
        held "seen" (J.dict ~key:(J.uuid ()) ~value:J.bool ()),
        "[seen]\nzz = true\n",
        "2:1: seen.zz[name]: This must be a UUID, like \
         01890a5d-ac96-7a3b-9e5a-5f1c2a7b8c9d. (malformed)" );
    Toml_row
      ( "an integer past OCaml's 63 bits",
        n J.int,
        "n = -9223372036854775808\n",
        "1:5: n: This is smaller than a whole number here can hold. (too_small)"
      );
    Toml_row
      ( "and within them",
        n J.int,
        "n = 4611686018427387903\n",
        {|{"n":4611686018427387903}|} );
    Toml_row
      ( "a float from an integer a double holds",
        n J.number,
        "n = 9007199254740991\n",
        {|{"n":9007199254740991}|} );
    Toml_row
      ( "and none a double is not exactly, as JSON's digits",
        n J.number,
        "n = 9007199254740993\n",
        "1:5: n: A number cannot hold this whole number exactly; describe it \
         as an int64. (too_large)" );
    Toml_row
      ( "a whole float, its digits apart",
        n J.int,
        "n = +1_000.0\n",
        {|{"n":1000}|} );
    Toml_row
      ( "one whole only to a double",
        n J.int,
        "n = 1.0000000000000000001\n",
        "1:5: n: This must be a whole number, not a fraction. (unexpected_type)"
      );
    Toml_row
      ( "inf, as a whole number",
        n J.int,
        "n = -inf\n",
        "1:5: n: This is smaller than a whole number written with a fraction \
         can hold. (too_small)" );
    Toml_row
      ( "nan, as a whole number",
        n J.int,
        "n = nan\n",
        "1:5: n: This must be a whole number, not a fraction. (unexpected_type)"
      );
    Toml_row
      ( "an instant is a date-time with its offset",
        n J.instant,
        "n = 2026-12-04T09:30:00+01:00\n",
        {|{"n":"2026-12-04T08:30:00.000Z"}|} );
    Toml_row
      ( "not text",
        n J.instant,
        "n = \"2026-12-04T09:30:00Z\"\n",
        "1:5: n: This must be an offset date-time, not text. (unexpected_type)"
      );
    Toml_row
      ( "nor a local date-time",
        n J.instant,
        "n = 2026-12-04T09:30:00\n",
        "1:5: n: This must be an offset date-time, not a local date-time. \
         (unexpected_type)" );
    Toml_row
      ( "a date is a local date",
        n J.date,
        "n = 2026-12-04\n",
        {|{"n":"2026-12-04"}|} );
    Toml_row
      ( "not a date-time",
        n J.date,
        "n = 2026-12-04T09:30:00Z\n",
        "1:5: n: This must be a local date, not an offset date-time. \
         (unexpected_type)" );
    Toml_row
      ( "text is not a date",
        n J.string,
        "n = 09:30:00\n",
        "1:5: n: This must be text, not a local time. (unexpected_type)" );
    Toml_row
      ( "nothing is null: an optional member left out",
        server,
        "host = \"a\"\nport = 1\n",
        {|{"host":"a","port":1,"tags":[],"ratio":1}|} );
    Toml_row
      ( "and a nullable value there",
        n (J.nullable J.int),
        "n = 1\n",
        {|{"n":1}|} );
    Toml_row
      ( "a document is a table",
        J.list J.int,
        "n = 1\n",
        "1:1: the document: This must be a list, not an object. \
         (unexpected_type)" );
    Toml_row
      ( "any value keeps its dates",
        J.Value.shape,
        "a = 1979-05-27\nb = 07:32:00\nc = 1979-05-27T07:32:00\n",
        {|{"a":"1979-05-27","b":"07:32:00","c":"1979-05-27T07:32:00"}|} );
  ]

let toml_own () =
  List.iter
    (fun (Toml_row (name, shape, text, expected)) ->
      Alcotest.(check string) name expected (placed shape text))
    toml_rows

(* TOML writes inf and nan, which a number reads as they are. *)
let infinite () =
  let n text =
    match J.Toml.decode (held "n" J.number) text with
    | Ok f -> Printf.sprintf "%h" f
    | Error ps -> P.list_to_string ps
  in
  Alcotest.(check (list string))
    "inf, -inf and nan"
    [ "infinity"; "-infinity"; "nan" ]
    (List.map n [ "n = inf\n"; "n = -inf\n"; "n = nan\n" ]);
  let codes shape =
    match J.Toml.decode (held "n" shape) "n = nan\n" with
    | Ok _ -> []
    | Error ps -> List.map (fun (p : P.t) -> P.code_to_string p.code) ps
  in
  Alcotest.(check (list (list string)))
    "nan meets no bound"
    [
      [ "too_small" ];
      [ "too_large" ];
      [ "too_small" ];
      [ "too_large" ];
      [ "not_a_multiple" ];
    ]
    (List.map codes
       [
         J.number_bounded ~min:0. ();
         J.number_bounded ~max:0. ();
         J.number_bounded ~above:0. ();
         J.number_bounded ~below:0. ();
         J.number_bounded ~multiple_of:0.5 ();
       ])

let limits () =
  Alcotest.(check string)
    "nesting past the limit, alone"
    "1:7: a[0][0]: This is nested more than 3 deep. (too_deep)"
    (match J.Toml.decode ~max_depth:3 J.Value.shape "a = [[[[1]]]]\n" with
    | Ok _ -> "read"
    | Error ps -> String.concat "; " (List.map P.to_string ps));
  Alcotest.(check (list string))
    "problems past the limit, and that there were more"
    [ "too_large"; "too_large"; "too_many_problems" ]
    (match
       J.Toml.decode ~max_problems:2
         (J.dict ~key:J.string ~value:(J.int_bounded ~max:1 ()) ())
         "a = 2\nb = 3\nc = 4\n"
     with
    | Ok _ -> [ "read" ]
    | Error ps -> List.map (fun (p : P.t) -> P.code_to_string p.code) ps);
  Alcotest.(check (list string))
    "problems the parser finds past the limit, and that there were more"
    [ "repeated_member"; "repeated_member"; "too_many_problems" ]
    (match
       J.Toml.decode ~max_problems:2 J.Value.shape
         (String.concat "" (List.init 301 (fun _ -> "a = 1\n")))
     with
    | Ok _ -> [ "read" ]
    | Error ps -> List.map (fun (p : P.t) -> P.code_to_string p.code) ps)

(* ------------------------------------------------------------------ *)
(* Kept to the byte, and read as written *)

let some = function Some x -> x | None -> Alcotest.fail "not built"

let kept () =
  let text =
    "# settings\r\n\
     title = \"TOML\"   # trailing\r\n\
     [owner] \r\n\
     \tname = 'Tom'\r\n\
     dob = 1979-05-27 07:32-08:00\r\n\
     [[points]]\r\n\
     x = 0xff_ff\r\n"
  in
  match D.parse text with
  | Error ps -> Alcotest.fail (P.list_to_string ps)
  | Ok doc -> Alcotest.(check string) "the same bytes" text (D.to_string doc)

let read_as_written () =
  let value text =
    match J.Toml.decode J.Value.shape text with
    | Ok v -> V.to_string v
    | Error ps -> P.list_to_string ps
  in
  List.iter
    (fun (name, text, expected) ->
      Alcotest.(check string) name expected (value text))
    [
      ("an empty document is an empty table", "", "{}");
      ( "members in the order the text first gives them",
        "z = 1\n[a]\n[b.c]\n[b]\nx = 2\n",
        {|{"z":1,"a":{},"b":{"c":{},"x":2}}|} );
      ( "integers exact, in every base",
        "a = 9007199254740993\nb = 0xDEAD_beef\nc = 0o755\nd = 0b11\ne = -0\n",
        {|{"a":9007199254740993,"b":3735928559,"c":493,"d":3,"e":0}|} );
      ( "a time without its seconds",
        "t = 07:32\nd = 1979-05-27t07:32z\n",
        {|{"t":"07:32:00","d":"1979-05-27T07:32:00Z"}|} );
      ( "a fraction past the nanosecond dropped, not rounded",
        "t = 00:00:00.9999999999\n",
        {|{"t":"00:00:00.999999999"}|} );
      ( "1.1's escapes",
        {|s = "\x41\eé\U0001F600"|} ^ "\n",
        {|{"s":"A\u001Bé😀"}|} );
      ( "a line-ending backslash, and quotes inside the delimiters",
        "s = \"\"\"\\\n   a \\\n  b\"\"\"\"\"\nl = '''\nx''''\n",
        {|{"s":"a b\"\"","l":"x'"}|} );
      ( "1.1's inline tables, across lines, a comma last",
        "t = {\n  a = 1, # one\n  b.c = 2,\n}\n",
        {|{"t":{"a":1,"b":{"c":2}}}|} );
    ]

(* ------------------------------------------------------------------ *)
(* Any document written out reads back as what it was written from *)

module Gen = QCheck.Gen

let keys = [ "a"; "b-c"; "1234"; "_"; ""; "a.b"; "ʎǝʞ"; "x y"; "q\"t"; "s'" ]

let bare k =
  (not (String.equal k ""))
  && String.for_all
       (function
         | 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '_' | '-' -> true | _ -> false)
       k

let basic s =
  let b = Buffer.create 16 in
  Buffer.add_char b '"';
  String.iter
    (function
      | '"' -> Buffer.add_string b "\\\""
      | '\\' -> Buffer.add_string b "\\\\"
      | '\n' -> Buffer.add_string b "\\n"
      | '\x1b' -> Buffer.add_string b "\\e"
      | c when Char.code c < 0x20 || Char.code c = 0x7f ->
          Buffer.add_string b (Printf.sprintf "\\u%04X" (Char.code c))
      | c -> Buffer.add_char b c)
    s;
  Buffer.add_char b '"';
  Buffer.contents b

let literal_ok s =
  String.for_all
    (fun c ->
      c <> '\'' && (c = '\t' || (Char.code c >= 0x20 && Char.code c <> 0x7f)))
    s

(* A key's spelling for its name. *)
let spell name =
  Gen.(
    if bare name then oneof_list [ name; basic name ]
    else if literal_ok name then oneof_list [ basic name; "'" ^ name ^ "'" ]
    else return (basic name))

let text_gen =
  Gen.(
    string_size
      ~gen:(oneof [ printable; oneof_list [ '\t'; '\n'; '\x1b'; '"'; '\\' ] ])
      (int_bound 8))

let scalar_gen =
  Gen.(
    oneof
      [
        map (fun b -> (V.Bool b, string_of_bool b)) bool;
        ( int64 >|= fun n ->
          ( V.Int n,
            if Int64.compare n 0L >= 0 && Int64.rem n 2L = 0L then
              Printf.sprintf "0x%Lx" n
            else Int64.to_string n ) );
        ( float_bound_inclusive 1e10 >|= fun f ->
          ( V.Number f,
            Printf.sprintf "%.17g" f |> fun s ->
            if String.exists (fun c -> c = '.' || c = 'e') s then s
            else s ^ ".0" ) );
        oneof_list
          [
            (V.Number Float.infinity, "+inf");
            (V.Number Float.neg_infinity, "-inf");
          ];
        ( text_gen >>= fun s ->
          (if literal_ok s then oneof_list [ basic s; "'" ^ s ^ "'" ]
           else return (basic s))
          >|= fun spelt -> (V.String s, spelt) );
        ( triple (int_range 0 9999) (int_range 1 12) (int_range 1 28)
        >|= fun (y, m, d) ->
          let date = some (V.Date.v ~year:y ~month:m ~day:d) in
          (V.Date date, Printf.sprintf "%04d-%02d-%02d" y m d) );
        ( pair (int_range 0 23) (int_range 0 59) >|= fun (h, mi) ->
          let time =
            some (V.Time.v ~hour:h ~minute:mi ~second:0 ~nanosecond:0)
          in
          (V.Time time, Printf.sprintf "%02d:%02d" h mi) );
      ])

type tree =
  | Leaf of V.t * string
  | Table of (string * tree) list
  | Tables of (string * tree) list list
  | Items of tree list

(* Values with distinct names a table, generated as what they read to, with
   their spelling. *)
let rec tree_gen depth =
  Gen.(
    if depth <= 0 then map (fun (v, s) -> Leaf (v, s)) scalar_gen
    else
      oneof_weighted
        [
          (4, map (fun (v, s) -> Leaf (v, s)) scalar_gen);
          ( 1,
            map
              (fun l -> Items l)
              (list_size (int_bound 3) (tree_gen (depth - 1))) );
          (1, map (fun m -> Table m) (members_gen (depth - 1)));
          ( 1,
            map
              (fun l -> Tables l)
              (list_size (int_range 1 3) (members_gen (depth - 1))) );
        ])

and members_gen depth =
  Gen.(
    list_size (int_bound 4) (pair (oneof_list keys) (tree_gen depth))
    >|= List.fold_left
          (fun acc (k, v) ->
            if List.mem_assoc k acc then acc else acc @ [ (k, v) ])
          [])

let rec value_of = function
  | Leaf (v, _) -> v
  | Items l -> V.Array (List.map value_of l)
  | Table m -> V.Object (List.map (fun (k, t) -> (k, value_of t)) m)
  | Tables l ->
      V.Array
        (List.map
           (fun m -> V.Object (List.map (fun (k, t) -> (k, value_of t)) m))
           l)

(* Written as a value on one line: an inline table or an array. *)
let rec inline t =
  Gen.(
    match t with
    | Leaf (_, s) -> return s
    | Items l ->
        flatten_list (List.map inline l) >|= fun l ->
        "[" ^ String.concat ", " l ^ "]"
    | Table m -> inline_table m
    | Tables l ->
        flatten_list (List.map inline_table l) >|= fun l ->
        "[ " ^ String.concat ",\n  " l ^ " ]")

and inline_table m =
  Gen.(
    flatten_list
      (List.map
         (fun (k, t) ->
           pair (spell k) (inline t) >|= fun (k, v) -> k ^ " = " ^ v)
         m)
    >>= function
    | [] -> oneof_list [ "{}"; "{ }"; "{\n}" ]
    | l ->
        oneof_list
          [
            "{ " ^ String.concat ", " l ^ " }";
            "{\n  " ^ String.concat ",\n  " l ^ ",\n}";
          ])

(* A table's members as lines of dotted keys under [prefix]: a table among
   them by dotted keys again or inline, and an empty one inline, since
   dotted keys make a table only by its members. *)
let rec dotted prefix m =
  Gen.(
    flatten_list
      (List.map
         (fun (k, t) ->
           spell k >>= fun spelt ->
           let key = prefix @ [ spelt ] in
           match t with
           | Table (_ :: _ as m') ->
               bool >>= fun again ->
               if again then dotted key m'
               else inline t >|= fun v -> [ (key, v) ]
           | Table [] | Leaf _ | Items _ | Tables _ ->
               inline t >|= fun v -> [ (key, v) ])
         m)
    >|= List.concat)

(* How a member of a table is written: on a line, as a value; as lines of
   dotted keys; under a header of its own; or by its tables' headers alone,
   with none of its own. *)
type spelt = Line | Dotted | Header | Implicit

let tables_only m =
  (not (List.is_empty m))
  && List.for_all
       (fun (_, t) ->
         match t with Table _ | Tables _ -> true | Leaf _ | Items _ -> false)
       m

(* A table written under its header: each member as a line -- a value, an
   inline table, an array of inline tables, a table's dotted keys -- or
   under a header of its own, chosen first, so every line is written before
   the first header, which would take the lines after it. Each name of a
   header is spelt as any of its spellings. A table with no header of its
   own has every member under one, [headers_only]. *)
let rec section ?(headers_only = false) nl header m =
  Gen.(
    flatten_list
      (List.map
         (fun (k, t) ->
           (match t with
             | Table m' ->
                 oneof_list
                   ((if headers_only then [] else [ Line ])
                   @ [ Header ]
                   @ (if headers_only || List.is_empty m' then []
                      else [ Dotted ])
                   @ if tables_only m' then [ Implicit ] else [])
             | Tables _ ->
                 oneof_list
                   (if headers_only then [ Header ] else [ Line; Header ])
             | Leaf _ | Items _ -> return Line)
           >|= fun how -> (k, t, how))
         m)
    >>= fun chosen ->
    let lines =
      List.filter
        (fun (_, _, how) ->
          match how with Line | Dotted -> true | Header | Implicit -> false)
        chosen
    in
    let below =
      List.filter
        (fun (_, _, how) ->
          match how with Header | Implicit -> true | Line | Dotted -> false)
        chosen
    in
    flatten_list
      (List.map
         (fun (k, t, how) ->
           (match (how, t) with
             | Dotted, Table m' -> dotted [] [ (k, Table m') ]
             | (Line | Dotted | Header | Implicit), _ ->
                 pair (spell k) (inline t) >|= fun (k, v) -> [ ([ k ], v) ])
           >>= fun keyed ->
           flatten_list
             (List.map
                (fun (key, v) ->
                  pair
                    (oneof_list [ ""; " "; "\t" ])
                    (oneof_list [ ""; "  # note" ])
                  >|= fun (ws, comment) ->
                  ws ^ String.concat "." key ^ " = " ^ v ^ comment ^ nl)
                keyed)
           >|= String.concat "")
         lines)
    >>= fun lines ->
    flatten_list
      (List.map
         (fun (k, t, how) ->
           spell k >>= fun spelt ->
           let path = header @ [ spelt ] in
           match (t, how) with
           | Table m', Implicit -> section ~headers_only:true nl path m'
           | Table m', (Line | Dotted | Header) ->
               section nl path m' >|= fun body ->
               nl ^ "[" ^ String.concat "." path ^ "]" ^ nl ^ body
           | Tables l, _ ->
               flatten_list
                 (List.map
                    (fun m' ->
                      section nl path m' >|= fun body ->
                      nl ^ "[[" ^ String.concat " . " path ^ "]]" ^ nl ^ body)
                    l)
               >|= String.concat ""
           | (Leaf _ | Items _), _ -> return "")
         below)
    >|= fun below -> String.concat "" lines ^ String.concat "" below)

let document_gen =
  Gen.(
    pair (members_gen 3) (oneof_list [ "\n"; "\r\n" ]) >>= fun (m, nl) ->
    section nl [] m >|= fun text -> (Table m, text))

let rec same (a : V.t) (b : V.t) =
  match (a, b) with
  | V.Object x, V.Object y ->
      List.length x = List.length y
      && List.for_all
           (fun (k, v) ->
             match List.assoc_opt k y with Some w -> same v w | None -> false)
           x
  | V.Array x, V.Array y ->
      List.length x = List.length y && List.for_all2 same x y
  | _ -> V.equal a b

let written_back =
  QCheck.Test.make ~name:"a document reads as what it was written from"
    ~count:500 (QCheck.make ~print:snd document_gen) (fun (tree, text) ->
      match D.parse text with
      | Error ps -> QCheck.Test.fail_report (P.list_to_string ps)
      | Ok doc ->
          let read = any text in
          if not (same (value_of tree) read) then
            QCheck.Test.fail_reportf "read as %s, written from %s"
              (V.to_string read)
              (V.to_string (value_of tree))
          else String.equal (D.to_string doc) text)

(* ------------------------------------------------------------------ *)
(* Written *)

let toml shape v =
  match J.Toml.encode shape v with
  | Ok s -> s
  | Error u -> "unwritable: " ^ J.Unwritable.to_string u

type written = Written : string * 'a J.t * 'a * string -> written

let day y m d = (y, m, d)

let instant text =
  match Ptime.of_rfc3339 text with
  | Ok (t, _, _) -> t
  | Error _ -> Alcotest.failf "no instant: %s" text

let plain_server =
  {
    host = "a";
    port = 80;
    tags = [];
    ratio = 1.;
    owner = None;
    started = None;
    day = None;
  }

let written_rows =
  let n shape = held "n" shape in
  [
    Written
      ( "an object's members, a float as a float, one left out omitted",
        server,
        plain_server,
        "host = \"a\"\nport = 80\ntags = []\nratio = 1.0\n" );
    Written
      ( "an object inside under its header, after the lines; dates as dates",
        server,
        {
          plain_server with
          tags = [ "p"; "q" ];
          ratio = 0.5;
          owner = Some { name = "b" };
          started = Some (instant "2026-12-04T08:30:00.500Z");
          day = Some (day 2026 12 4);
        },
        "host = \"a\"\n\
         port = 80\n\
         tags = [\"p\", \"q\"]\n\
         ratio = 0.5\n\
         started = 2026-12-04T08:30:00.5Z\n\
         day = 2026-12-04\n\n\
         [owner]\n\
         name = \"b\"\n" );
    Written
      ( "a list of objects as an array of tables",
        held "owners" (J.list owner),
        [ { name = "a" }; { name = "b" } ],
        "[[owners]]\nname = \"a\"\n\n[[owners]]\nname = \"b\"\n" );
    Written
      ( "and within an array, inline",
        held "m" (J.list (J.list owner)),
        [ [ { name = "a" } ]; [] ],
        "m = [[{ name = \"a\" }], []]\n" );
    Written
      ( "a table holding only tables, under theirs alone",
        held "a" (held "b" (held "c" J.int)),
        1,
        "[a.b]\nc = 1\n" );
    Written
      ( "an object of a union, its tag first",
        figure,
        Circle 2.,
        "type = \"circle\"\nradius = 2.0\n" );
    Written
      ( "a map, its names bare where TOML allows",
        held "d" (J.dict ~key:J.string ~value:J.int ()),
        [ ("a b", 1); ("c-1", 2); ("", 3) ],
        "[d]\n\"a b\" = 1\nc-1 = 2\n\"\" = 3\n" );
    Written
      ( "a map keyed by dates, its names their text",
        held "days" (J.dict ~key:J.date ~value:J.int ()),
        [ (day 2026 12 4, 1) ],
        "[days]\n2026-12-04 = 1\n" );
    Written ("inf", n J.number, Float.infinity, "n = inf\n");
    Written ("-inf", n J.number, Float.neg_infinity, "n = -inf\n");
    Written ("nan", n J.number, Float.nan, "n = nan\n");
    Written ("an exponent", n J.number, 1e21, "n = 1e+21\n");
    Written ("-0", n J.number, -0., "n = -0.0\n");
    Written
      ("all 64 bits", n J.int64, Int64.min_int, "n = -9223372036854775808\n");
    Written
      ( "text escaped as TOML 1.0 escapes it",
        n J.string,
        "a\"b\\c\n\x7f\x01é",
        "n = \"a\\\"b\\\\c\\n\\u007F\\u0001é\"\n" );
    Written
      ( "a member that writes null, left out where it reads back as null",
        J.Object.map Fun.id
        |> J.Object.mem "n" (J.nullable J.int) ~absent:None ~enc:Fun.id
        |> J.Object.finish,
        None,
        "" );
    Written
      ( "any value, its dates as they are",
        J.Value.shape,
        J.Value.Object
          [
            ("i", J.Value.Int 1L);
            ("f", J.Value.Number 1.);
            ("t", J.Value.Array [ J.Value.Bool true; J.Value.String "x" ]);
          ],
        "i = 1\nf = 1.0\nt = [true, \"x\"]\n" );
    Written
      ( "the document a table: refused otherwise",
        J.list J.int,
        [ 1 ],
        "unwritable: the value: A TOML document is a table, and this is not \
         written as one. (unspellable)" );
    Written
      ( "no null in an array",
        held "l" (J.list (J.nullable J.int)),
        [ Some 1; None ],
        "unwritable: l[1]: TOML has no null. (unspellable)" );
    Written
      ( "nor in a map",
        held "d" (J.dict ~key:J.string ~value:(J.nullable J.int) ()),
        [ ("a", None) ],
        "unwritable: d[0]: TOML has no null. (unspellable)" );
    Written
      ( "nor in any value",
        J.Value.shape,
        J.Value.Object [ ("a", J.Value.Null) ],
        "unwritable: a: TOML has no null. (unspellable)" );
    Written
      ( "nor for a member read as another value when left out",
        J.Object.map Fun.id
        |> J.Object.mem "n" (J.nullable J.int) ~absent:(Some 5) ~enc:Fun.id
        |> J.Object.finish,
        None,
        "unwritable: n: TOML has no null, and this member left out reads as \
         another value. (unspellable)" );
    Written
      ( "nor for a required member, which left out would not read back",
        held "n" (J.nullable J.int),
        None,
        "unwritable: n: TOML has no null, and this member left out reads as \
         another value. (unspellable)" );
  ]

let written_exactly () =
  List.iter
    (fun (Written (name, shape, v, expected)) ->
      Alcotest.(check string) name expected (toml shape v))
    written_rows

(* What JSON's writer refuses, TOML's refuses at the same place in the same
   words. *)
type refused = Refused : string * 'a J.t * 'a -> refused

let refused_alike () =
  let read_only =
    J.Object.map Fun.id |> J.Object.mem "n" J.int |> J.Object.finish
  in
  List.iter
    (fun (Refused (name, shape, v)) ->
      let json =
        match J.Json.encode shape v with
        | Ok s -> "written: " ^ s
        | Error u -> J.Unwritable.to_string u
      in
      Alcotest.(check string)
        name json
        (match J.Toml.encode shape v with
        | Ok s -> "written: " ^ s
        | Error u -> J.Unwritable.to_string u))
    [
      Refused ("a bound", server, { plain_server with port = 70000 });
      Refused ("a count", server, { plain_server with tags = [ "a"; "b"; "c" ] });
      Refused ("text not UTF-8", server, { plain_server with host = "\xff" });
      Refused ("a member read only", read_only, 1);
      Refused
        ( "a map's name twice",
          held "d" (J.dict ~key:J.string ~value:J.int ()),
          [ ("a", 1); ("a", 2) ] );
      Refused
        ( "a map's name not text",
          held "d" (J.dict ~key:J.int ~value:J.int ()),
          [ (1, 1) ] );
      Refused
        ( "any value's member twice",
          J.Value.shape,
          J.Value.Object [ ("a", J.Value.Int 1L); ("a", J.Value.Int 2L) ] );
      Refused
        ( "nested past the limit",
          J.Value.shape,
          J.Value.Object
            [
              ( "a",
                List.init 600 Fun.id
                |> List.fold_left (fun v _ -> J.Value.Array [ v ]) J.Value.Null
              );
            ] );
    ]

(* Every value written reads back as itself, its sort kept: an integer an
   integer, a float a float. *)
let rec exactly (a : V.t) (b : V.t) =
  match (a, b) with
  | V.Object x, V.Object y ->
      List.length x = List.length y
      && List.for_all
           (fun (k, v) ->
             match List.assoc_opt k y with
             | Some w -> exactly v w
             | None -> false)
           x
  | V.Array x, V.Array y ->
      List.length x = List.length y && List.for_all2 exactly x y
  | V.Int x, V.Int y -> Int64.equal x y
  | V.Number x, V.Number y -> Float.equal x y
  | (V.Int _ | V.Number _), _ | _, (V.Int _ | V.Number _) -> false
  | _ -> V.equal a b

let any_written_back =
  QCheck.Test.make ~name:"any value written reads back as itself" ~count:500
    (QCheck.make ~print:snd document_gen) (fun (tree, _) ->
      let v = value_of tree in
      match J.Toml.encode J.Value.shape v with
      | Error u -> QCheck.Test.fail_report (J.Unwritable.to_string u)
      | Ok text ->
          let read = any text in
          exactly v read
          || QCheck.Test.fail_reportf "read as %s, from\n%s" (V.to_string read)
               text)

let server_gen =
  Gen.(
    let text = string_size ~gen:printable (int_bound 6) in
    let ratio = oneof [ float_bound_inclusive 1e6; return 0.5; return 1e300 ] in
    let date = map3 day (int_range 1 9999) (int_range 1 12) (int_range 1 28) in
    let started =
      map
        (fun s ->
          Ptime.add_span Ptime.epoch (Ptime.Span.of_int_s s)
          |> Option.value ~default:Ptime.epoch)
        (int_range 0 2_000_000_000)
    in
    map
      (fun ((host, port, tags), (ratio, owner, started, day)) ->
        { host; port; tags; ratio; owner; started; day })
      (pair
         (triple text (int_range 1 65535) (list_size (int_bound 2) text))
         (quad ratio
            (option (map (fun name -> { name }) text))
            (option started) (option date))))

let described_written_back =
  QCheck.Test.make ~name:"a described value written reads back as itself"
    ~count:500
    (QCheck.make ~print:(fun s -> toml server s) server_gen)
    (fun v ->
      match J.Toml.encode server v with
      | Error u -> QCheck.Test.fail_report (J.Unwritable.to_string u)
      | Ok text -> (
          match J.Toml.decode server text with
          | Error ps -> QCheck.Test.fail_report (P.list_to_string ps)
          | Ok w ->
              Result.equal ~ok:String.equal ~error:String.equal
                (Result.map_error J.Unwritable.to_string
                   (J.Json.encode server v))
                (Result.map_error J.Unwritable.to_string
                   (J.Json.encode server w))))

(* ------------------------------------------------------------------ *)
(* Written into a document *)

let written_into shape text v =
  match D.parse text with
  | Error ps -> "unread: " ^ P.list_to_string ps
  | Ok doc -> (
      match D.write shape doc v with
      | Ok doc -> D.to_string doc
      | Error u -> "unwritable: " ^ J.Unwritable.to_string u)

type edit = Edit : string * 'a J.t * string * 'a * string -> edit

let kept_server =
  {|# A server
host = "a"   # where
port = 0x50

# who runs it
[owner]
name = "b"
|}

let with_owner = { plain_server with owner = Some { name = "b" } }

(* A table that must be written, whose one member is left out at its
   default. *)
let defaulted =
  let inner =
    J.Object.map Fun.id
    |> J.Object.mem "x" J.int ~absent:0 ~enc:Fun.id
    |> J.Object.finish
  in
  J.Object.map Fun.id |> J.Object.mem "a" inner ~enc:Fun.id |> J.Object.finish

let edit_rows =
  let v = J.Value.shape in
  [
    Edit
      ( "1. unchanged, every byte kept, however spelt",
        server,
        kept_server,
        with_owner,
        kept_server );
    Edit
      ( "and a float written as an integer",
        server,
        "host = \"a\"\nport = 1\nratio = 20\n",
        { plain_server with port = 1; ratio = 20. },
        "host = \"a\"\nport = 1\nratio = 20\n" );
    Edit
      ( "2. a changed value replaced in place, its comment kept",
        server,
        kept_server,
        { with_owner with host = "c" },
        {|# A server
host = "c"   # where
port = 0x50

# who runs it
[owner]
name = "b"
|}
      );
    Edit
      ( "and one on many lines",
        server,
        "host = \"a\"\nport = 1\ntags = [\n  \"p\",\n]  # two at most\n",
        { plain_server with port = 1; tags = [ "q" ] },
        "host = \"a\"\nport = 1\ntags = [\"q\"]  # two at most\n" );
    Edit
      ( "and one under a dotted key",
        server,
        "owner.name = \"b\"\nhost = \"a\"\nport = 1\n",
        { plain_server with port = 1; owner = Some { name = "c" } },
        "owner.name = \"c\"\nhost = \"a\"\nport = 1\n" );
    Edit
      ( "and an inline table, whole",
        server,
        "host = \"a\"\nport = 1\nowner = { name = \"b\" }\n",
        { plain_server with port = 1; owner = Some { name = "c" } },
        "host = \"a\"\nport = 1\nowner = { name = \"c\" }\n" );
    Edit
      ( "3. a member removed with its line, and the comment above it",
        server,
        "host = \"a\"\nport = 1\n\n# the day\nday = 2026-12-04\n",
        { plain_server with port = 1 },
        "host = \"a\"\nport = 1\n\n" );
    Edit
      ( "and one under a dotted key",
        server,
        "host = \"a\"\nowner.name = \"b\"\nport = 1\n",
        { plain_server with port = 1 },
        "host = \"a\"\nport = 1\n" );
    Edit
      ( "and a table of dotted keys the value keeps empty, kept empty",
        v,
        "a.b = 1\nc = 2\n",
        J.Value.Object [ ("a", J.Value.Object []); ("c", J.Value.Int 2L) ],
        "c = 2\n\n[a]\n" );
    Edit
      ( "and one its header's path made",
        v,
        "[a.b]\nx = 1\n",
        J.Value.Object [ ("a", J.Value.Object []) ],
        "[a]\n" );
    Edit
      ( "and one of dotted keys under a header",
        v,
        "[t]\na.b = 1\n",
        J.Value.Object [ ("t", J.Value.Object [ ("a", J.Value.Object []) ]) ],
        "[t]\n\n[t.a]\n" );
    Edit
      ( "and one inside a table of dotted keys",
        v,
        "a.b.c = 1\n",
        J.Value.Object [ ("a", J.Value.Object [ ("b", J.Value.Object []) ]) ],
        "a.b = {}\n" );
    Edit
      ( "and one whose members are all set back to their defaults",
        defaulted,
        "a.x = 1\n",
        0,
        "[a]\n" );
    Edit
      ( "4. a table removed with its header, its lines and its comment",
        server,
        kept_server,
        plain_server,
        "# A server\nhost = \"a\"   # where\nport = 0x50\n\n" );
    Edit
      ( "and the comment above the next header kept",
        v,
        "[a]\nx = 1\n[a.b]\ny = 2\n\n# c\n[c]\nz = 3\n",
        J.Value.Object [ ("c", J.Value.Object [ ("z", J.Value.Int 3L) ]) ],
        "# c\n[c]\nz = 3\n" );
    Edit
      ( "5. a new member after the last, laid out as it is",
        server,
        "host=\"a\"\n  port=1\n\n[owner]\nname = \"b\"\n",
        { plain_server with port = 1; ratio = 0.5; owner = Some { name = "b" } },
        "host=\"a\"\n  port=1\n  ratio=0.5\n\n[owner]\nname = \"b\"\n" );
    Edit
      ( "and a new table after the last",
        server,
        "host = \"a\"\nport = 1\n",
        { plain_server with port = 1; owner = Some { name = "b" } },
        "host = \"a\"\nport = 1\n\n[owner]\nname = \"b\"\n" );
    Edit
      ( "and the document's first, before its first header",
        server,
        "[owner]\nname = \"b\"\n",
        { plain_server with port = 1; owner = Some { name = "b" } },
        "host = \"a\"\nport = 1\n\n[owner]\nname = \"b\"\n" );
    Edit
      ( "and to a table its header's path made, under a header of its own",
        v,
        "[a.b]\nx = 1\n",
        J.Value.Object
          [
            ( "a",
              J.Value.Object
                [
                  ("b", J.Value.Object [ ("x", J.Value.Int 1L) ]);
                  ("y", J.Value.Int 2L);
                ] );
          ],
        "[a.b]\nx = 1\n\n[a]\ny = 2\n" );
    Edit
      ( "and to a table of dotted keys, as one",
        v,
        "a.x = 1\n",
        J.Value.Object
          [
            ( "a",
              J.Value.Object [ ("x", J.Value.Int 1L); ("y", J.Value.Int 2L) ] );
          ],
        "a.x = 1\na.y = 2\n" );
    Edit
      ( "and after a last line with no newline",
        server,
        "host = \"a\"\nport = 1",
        { plain_server with port = 1; day = Some (day 2026 12 4) },
        "host = \"a\"\nport = 1\nday = 2026-12-04\n" );
    Edit
      ( "and with the document's line ends",
        server,
        "host = \"a\"\r\nport = 1\r\n",
        { plain_server with port = 1; owner = Some { name = "b" } },
        "host = \"a\"\r\nport = 1\r\n\r\n[owner]\r\nname = \"b\"\r\n" );
    Edit
      ( "6. a member set back to its default leaves the file",
        server,
        "host = \"a\"\nport = 1\nratio = 0.5\n",
        { plain_server with port = 1 },
        "host = \"a\"\nport = 1\n" );
    Edit
      ( "7. an array of tables, element by element",
        held "owners" (J.list owner),
        "[[owners]]\nname = \"a\"\n\n[[owners]]  # second\nname = \"b\"\n",
        [ { name = "a" }; { name = "c" }; { name = "d" } ],
        "[[owners]]\n\
         name = \"a\"\n\n\
         [[owners]]  # second\n\
         name = \"c\"\n\n\
         [[owners]]\n\
         name = \"d\"\n" );
    Edit
      ( "and one removed whole",
        held "owners" (J.list owner),
        "[[owners]]\nname = \"a\"\n\n# the second\n[[owners]]\nname = \"b\"\n",
        [ { name = "a" } ],
        "[[owners]]\nname = \"a\"\n\n" );
    Edit
      ( "and one added where a removed table was, after what stays",
        J.Value.shape,
        "[[a]]\nx = 1\n\n[[a.b]]\ny = 1\n\n[c]\n",
        J.Value.Object
          [
            ( "a",
              J.Value.Array
                [
                  J.Value.Object
                    [
                      ( "c",
                        J.Value.Array
                          [ J.Value.Object [ ("z", J.Value.Int 1L) ] ] );
                    ];
                ] );
            ("c", J.Value.Object []);
          ],
        "[[a]]\n\n[[a.c]]\nz = 1\n\n[c]\n" );
    Edit
      ( "and a table added after the document's lines, its tables all gone",
        J.Value.shape,
        "\n[[t]]\nx = 1\n",
        J.Value.Object
          [
            ("n", J.Value.Int 1L);
            ("u", J.Value.Object [ ("y", J.Value.Int 2L) ]);
          ],
        "\nn = 1\n\n[u]\ny = 2\n" );
    Edit
      ( "and to a table its header's path made, every table of it removed, \
         after the lines above",
        v,
        "s = 1\nq = 2\n\n[t.a]\n",
        J.Value.Object
          [
            ("s", J.Value.Int 1L);
            ("t", J.Value.Object [ ("b", J.Value.Bool true) ]);
          ],
        "s = 1\n\n[t]\nb = true\n" );
    Edit
      ( "and the document's lines added before it, past a blank first line",
        v,
        "\n[t.b]\nx = 1\n",
        J.Value.Object
          [
            ("t", J.Value.Object [ ("b", J.Value.Int 1L) ]);
            ("r", J.Value.Int 2L);
          ],
        "\nr = 2\n\n[t]\nb = 1\n" );
    Edit
      ( "8. a member the description does not declare kept",
        server,
        "host = \"a\"\nport = 1\nextra = true\n",
        { plain_server with host = "b"; port = 1 },
        "host = \"b\"\nport = 1\nextra = true\n" );
    Edit
      ( "and a map's member removed, every one the value's",
        held "d" (J.dict ~key:J.string ~value:J.int ()),
        "[d]\na = 1\nb = 2\n",
        [ ("a", 1) ],
        "[d]\na = 1\n" );
    Edit
      ( "and another case's member, its union's",
        figure,
        "type = \"circle\"\nradius = 2.0\n",
        Square 3.,
        "type = \"square\"\nside = 3.0\n" );
    Edit
      ( "what cannot be written refused, as encode refuses it",
        server,
        kept_server,
        { with_owner with port = 70000 },
        "unwritable: port: This must be at most 65535. (out_of_bounds)" );
  ]

(* A member whose absent cannot be written -- a name past its bound -- and
   an instant after it, which must still be written as one. *)
type stamped = { names : (string * int) list; at : Ptime.t }

let stamped =
  J.Object.map (fun names at -> { names; at })
  |> J.Object.mem "names"
       (J.dict ~key:(J.string_bounded ~max_length:1 ()) ~value:J.int ())
       ~absent:[ ("long", 1) ]
       ~enc:(fun s -> s.names)
  |> J.Object.mem "at" J.instant ~enc:(fun s -> s.at)
  |> J.Object.finish

let placement_rows =
  let v = J.Value.shape in
  let table members = J.Value.Object members in
  [
    Edit
      ( "a member written into its table, whose header follows a table inside it",
        v,
        "[a.b]\nk = 1\n\n[a]\n",
        table
          [
            ( "a",
              table
                [
                  ("b", table [ ("k", J.Value.Int 1L) ]); ("z", J.Value.Int 2L);
                ] );
          ],
        "[a.b]\nk = 1\n\n[a]\nz = 2\n" );
    Edit
      ( "and such a table removed, the tables between kept",
        v,
        "[a.b]\nk = 1\n\n[x]\ny = 1\n\n[a]\nm = 1\n",
        table [ ("x", table [ ("y", J.Value.Int 1L) ]) ],
        "[x]\ny = 1\n\n" );
    Edit
      ( "an instant the document holds kept as it is spelt",
        J.dict ~key:J.string ~value:J.instant (),
        "t = 1979-05-27T07:32:00-08:00 # local\n",
        [ ("t", instant "1979-05-27T15:32:00Z") ],
        "t = 1979-05-27T07:32:00-08:00 # local\n" );
    Edit
      ( "an instant written as one after an absent that cannot be",
        stamped,
        "",
        { names = []; at = instant "1979-05-27T07:32:00Z" },
        "at = 1979-05-27T07:32:00Z\n\n[names]\n" );
    Edit
      ( "a table added after the last, a dotted table at the start removed",
        v,
        "a.b = 1\nc = 2\n\n[x]\ny = 1\n",
        table
          [
            ("c", J.Value.Int 2L);
            ("x", table [ ("y", J.Value.Int 1L) ]);
            ("new", table [ ("q", J.Value.Int 1L) ]);
          ],
        "c = 2\n\n[x]\ny = 1\n\n[new]\nq = 1\n" );
    Edit
      ( "one blank line before a table added to a document with no last newline",
        v,
        "[t]\nx = 1",
        table
          [
            ("t", table [ ("x", J.Value.Int 1L); ("y", J.Value.Int 2L) ]);
            ("u", table [ ("k", J.Value.Int 1L) ]);
          ],
        "[t]\nx = 1\ny = 2\n\n[u]\nk = 1\n" );
  ]

let placements () =
  List.iter
    (fun (Edit (name, shape, text, v, expected)) ->
      Alcotest.(check string) name expected (written_into shape text v))
    placement_rows

let edits () =
  List.iter
    (fun (Edit (name, shape, text, v, expected)) ->
      Alcotest.(check string) name expected (written_into shape text v))
    edit_rows

let unchanged_kept =
  QCheck.Test.make
    ~name:"a document's own value written into it changes nothing" ~count:500
    (QCheck.make ~print:snd document_gen) (fun (_, text) ->
      String.equal text (written_into J.Value.shape text (any text)))

let any_written_into =
  QCheck.Test.make ~name:"any value written into any document reads as itself"
    ~count:500
    (QCheck.make
       ~print:(fun ((_, text), (tree, _)) ->
         text ^ "\n----\n" ^ V.to_string (value_of tree))
       (Gen.pair document_gen document_gen))
    (fun ((_, text), (tree, _)) ->
      let v = value_of tree in
      let written = written_into J.Value.shape text v in
      match D.parse written with
      | Error ps ->
          QCheck.Test.fail_reportf "%s\n%s" (P.list_to_string ps) written
      | Ok _ ->
          same v (any written)
          || QCheck.Test.fail_reportf "read as %s, written\n%s"
               (V.to_string (any written))
               written)

let described_written_into =
  QCheck.Test.make
    ~name:"a described value written into a document reads as itself" ~count:500
    (QCheck.make
       ~print:(fun (a, b) -> toml server a ^ "\n----\n" ^ toml server b)
       (Gen.pair server_gen server_gen))
    (fun (a, b) ->
      let text = "# kept\nextra = 1\n" ^ toml server a in
      let written = written_into server text b in
      match J.Toml.decode server written with
      | Error ps ->
          QCheck.Test.fail_reportf "%s\n%s" (P.list_to_string ps) written
      | Ok w ->
          Result.equal ~ok:String.equal ~error:String.equal
            (Result.map_error J.Unwritable.to_string (J.Json.encode server b))
            (Result.map_error J.Unwritable.to_string (J.Json.encode server w))
          && String.starts_with ~prefix:"# kept\nextra = 1\n" written
          || QCheck.Test.fail_reportf "written\n%s" written)

let () =
  Alcotest.run "toml"
    [
      ( "documents",
        [
          Alcotest.test_case "toml-test 1.1" `Quick suite;
          Alcotest.test_case "the same verdict as JSON" `Quick same_verdict;
          QCheck_alcotest.to_alcotest same_number;
          Alcotest.test_case "what is TOML's own" `Quick toml_own;
          Alcotest.test_case "depth and problems past their limits" `Quick
            limits;
          Alcotest.test_case "inf and nan" `Quick infinite;
          Alcotest.test_case "what is refused, and where" `Quick refusals;
          Alcotest.test_case "kept to the byte" `Quick kept;
          Alcotest.test_case "read as written" `Quick read_as_written;
          QCheck_alcotest.to_alcotest written_back;
        ] );
      ( "written",
        [
          Alcotest.test_case "laid out as TOML lays out" `Quick written_exactly;
          Alcotest.test_case "refused as JSON refuses" `Quick refused_alike;
          QCheck_alcotest.to_alcotest any_written_back;
          QCheck_alcotest.to_alcotest described_written_back;
        ] );
      ( "written into a document",
        [
          Alcotest.test_case "the edit rows" `Quick edits;
          Alcotest.test_case "where a table goes, and an instant kept" `Quick
            placements;
          QCheck_alcotest.to_alcotest unchanged_kept;
          QCheck_alcotest.to_alcotest any_written_into;
          QCheck_alcotest.to_alcotest described_written_into;
        ] );
    ]
