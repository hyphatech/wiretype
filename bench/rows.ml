(* Every row measured: what is done, to which document, by which library.
   Before a row is measured, the work is checked to be the same in every
   library -- each reads back what each writes as the same value -- or the
   comparison would be of different work. *)

module J = Wiretype
module D = Documents

type group =
  | Typed_read
  | Typed_write
  | Tree_read
  | Problems
  | Toml_parse
  | Toml_read
  | Toml_write
  | Toml_edit
  | Reader_paths
[@@deriving wiretype]

let title = function
  | Typed_read -> "JSON read by a description"
  | Typed_write -> "JSON written by a description"
  | Tree_read -> "JSON read as a tree"
  | Problems -> "JSON read with every problem found"
  | Toml_parse -> "TOML parsed, kept to the byte"
  | Toml_read -> "TOML read by a description"
  | Toml_write -> "TOML written"
  | Toml_edit -> "TOML edited: one member changed"
  | Reader_paths -> "JSON reader's paths"

let groups =
  [
    Typed_read;
    Typed_write;
    Tree_read;
    Problems;
    Toml_parse;
    Toml_read;
    Toml_write;
    Toml_edit;
    Reader_paths;
  ]

type library = Wiretype | Yojson | Jsont | Toml [@@deriving wiretype]

let rank_of_group = function
  | Typed_read -> 0
  | Typed_write -> 1
  | Tree_read -> 2
  | Problems -> 3
  | Toml_parse -> 4
  | Toml_read -> 5
  | Toml_write -> 6
  | Toml_edit -> 7
  | Reader_paths -> 8

let same_group a b = Int.equal (rank_of_group a) (rank_of_group b)

let rank_of_library = function
  | Wiretype -> 0
  | Yojson -> 1
  | Jsont -> 2
  | Toml -> 3

let same_library a b = Int.equal (rank_of_library a) (rank_of_library b)

let library_name = function
  | Wiretype -> "wiretype"
  | Yojson -> "yojson"
  | Jsont -> "jsont"
  | Toml -> "toml"

type t = {
  group : group;
  document : string;
  library : library;
  bytes : int;  (** read, or written: what a second of it moves *)
  run : unit -> unit;
}

exception Different of string

let different fmt = Printf.ksprintf (fun s -> raise (Different s)) fmt

let ok what = function
  | Ok v -> v
  | Error problems ->
      different "%s: %s" what (J.Problem.list_to_string problems)

let written what = function
  | Ok s -> s
  | Error u -> different "%s: %s" what (J.Unwritable.to_string u)

(* A document of a type every library describes. *)
type 'a described = {
  name : string;
  value : 'a;
  shape : 'a J.t;
  to_yojson : 'a -> Yojson.Safe.t;
  of_yojson : Yojson.Safe.t -> 'a;
  jsont : 'a Jsont.t;
}

type typed = Typed : 'a described -> typed

let typed =
  [
    Typed
      {
        name = "an answer of 5 records";
        value = D.answer 5;
        shape = D.answer_shape;
        to_yojson = D.yojson_of_answer;
        of_yojson = D.answer_of_yojson;
        jsont = Jsont_shapes.answer;
      };
    Typed
      {
        name = "an answer of 50 records";
        value = D.answer 50;
        shape = D.answer_shape;
        to_yojson = D.yojson_of_answer;
        of_yojson = D.answer_of_yojson;
        jsont = Jsont_shapes.answer;
      };
    Typed
      {
        name = "a timeline of 300 posts";
        value = D.timeline 300;
        shape = D.timeline_shape;
        to_yojson = D.yojson_of_timeline;
        of_yojson = D.timeline_of_yojson;
        jsont = Jsont_shapes.timeline;
      };
    Typed
      {
        name = "a map of 20 polygons";
        value = D.geo ~features:20 ~points:600;
        shape = D.geo_shape;
        to_yojson = D.yojson_of_geo;
        of_yojson = D.geo_of_yojson;
        jsont = Jsont_shapes.geo;
      };
  ]

let jsont_write t v =
  match Jsont_bytesrw.encode_string t v with
  | Ok s -> s
  | Error e -> different "jsont writes: %s" e

let jsont_read t text =
  match Jsont_bytesrw.decode_string t text with
  | Ok v -> v
  | Error e -> different "jsont reads: %s" e

let typed_rows (type a)
    ({ name; value; shape; to_yojson; of_yojson; jsont } : a described) =
  let write v = written name (J.Json.encode shape v) in
  let read text = ok name (J.Json.decode shape text) in
  let text = write value in
  (* What each writes reads back as the value, and what each reads of
     wiretype's text writes back as it. *)
  let same library s =
    if not (String.equal (write (read s)) text) then
      different "%s: %s writes another value" name library
  in
  let yojson_text = Yojson.Safe.to_string (to_yojson value) in
  let jsont_text = jsont_write jsont value in
  same "wiretype" (write (read text));
  same "yojson" yojson_text;
  same "yojson" (write (of_yojson (Yojson.Safe.from_string text)));
  same "jsont" jsont_text;
  same "jsont" (write (jsont_read jsont text));
  let row group library bytes run =
    { group; document = name; library; bytes; run }
  in
  let n = String.length text in
  [
    row Typed_read Wiretype n (fun () -> ignore (read text : a));
    row Typed_read Yojson n (fun () ->
        ignore (of_yojson (Yojson.Safe.from_string text) : a));
    row Typed_read Jsont n (fun () -> ignore (jsont_read jsont text : a));
    row Typed_write Wiretype n (fun () -> ignore (write value : string));
    row Typed_write Yojson (String.length yojson_text) (fun () ->
        ignore (Yojson.Safe.to_string (to_yojson value) : string));
    row Typed_write Jsont (String.length jsont_text) (fun () ->
        ignore (jsont_write jsont value : string));
  ]

(* Each reads the text to its own tree: wiretype's Value.t, yojson's
   Yojson.Safe.t, jsont's Jsont.json. *)
let tree_rows (name, text) =
  let n = String.length text in
  let wiretype () = ok name (J.Json.decode J.Value.shape text)
  and yojson () = Yojson.Safe.from_string text
  and jsont () = jsont_read Jsont.json text in
  ignore (wiretype () : J.Value.t);
  ignore (yojson () : Yojson.Safe.t);
  ignore (jsont () : Jsont.json);
  let row library run =
    { group = Tree_read; document = name; library; bytes = n; run }
  in
  [
    row Wiretype (fun () -> ignore (wiretype () : J.Value.t));
    row Yojson (fun () -> ignore (yojson () : Yojson.Safe.t));
    row Jsont (fun () -> ignore (jsont () : Jsont.json));
  ]

let trees =
  let text shape v = written "a tree" (J.Json.encode shape v) in
  [
    ("an answer of 50 records", text D.answer_shape (D.answer 50));
    ("a timeline of 300 posts", text D.timeline_shape (D.timeline 300));
    ("a map of 20 polygons", text D.geo_shape (D.geo ~features:20 ~points:600));
    ("a catalogue of 300 events", text J.Value.shape (D.catalogue 300));
  ]

(* The timeline with a problem in every tenth post and every fifteenth
   author: all fifty are found, where a reader that stops at the first
   finds one. *)
let problems_row () =
  let name = "a timeline of 300 posts, 50 problems" in
  let value = written name (J.to_value D.timeline_shape (D.timeline 300)) in
  let set members name v =
    List.map
      (fun (n, old) -> if String.equal n name then (n, v) else (n, old))
      members
  in
  let spoilt i (status : J.Value.t) =
    match status with
    | Object members ->
        let members =
          if i mod 10 = 0 then set members "retweet_count" (String "many")
          else members
        in
        let members =
          if i mod 15 = 0 then
            List.map
              (fun (n, (v : J.Value.t)) ->
                match v with
                | Object user when String.equal n "user" ->
                    (n, J.Value.Object (set user "verified" (Int 1L)))
                | v -> (n, v))
              members
          else members
        in
        J.Value.Object members
    | other -> other
  in
  let value : J.Value.t =
    match value with
    | Object members ->
        Object
          (List.map
             (fun (n, (v : J.Value.t)) ->
               match v with
               | Array statuses when String.equal n "statuses" ->
                   (n, J.Value.Array (List.mapi spoilt statuses))
               | v -> (n, v))
             members)
    | other -> other
  in
  let text = written name (J.Json.encode J.Value.shape value) in
  let read () = J.Json.decode D.timeline_shape text in
  (match read () with
  | Error problems when List.length problems = 50 -> ()
  | Error problems ->
      different "%s: %d problems found" name (List.length problems)
  | Ok _ -> different "%s: read" name);
  {
    group = Problems;
    document = name;
    library = Wiretype;
    bytes = String.length text;
    run = (fun () -> ignore (read () : (D.timeline, J.Problem.t list) result));
  }

(* A TOML document of a type: parsed by both libraries, read by a
   description, written, and edited by wiretype. toml's writer prints the
   tree it parsed, having no description. *)
type 'a toml_described = {
  name : string;
  value : 'a;
  shape : 'a J.t;
  changed : 'a;
}

type toml = Toml_doc : 'a toml_described -> toml

let tomls =
  let answer n =
    let value = D.answer n in
    Toml_doc
      {
        name = Printf.sprintf "an answer of %d records" n;
        value;
        shape = D.answer_shape;
        changed = { value with count = n + 1 };
      }
  in
  let manifest =
    let value = D.manifest ~dependencies:40 in
    Toml_doc
      {
        name = "a manifest of 40 dependencies";
        value;
        shape = D.manifest_shape;
        changed =
          { value with package = { value.package with version = "0.8.1" } };
      }
  in
  [ manifest; answer 50; answer 2000 ]

let toml_rows (type a) ({ name; value; shape; changed } : a toml_described) =
  let text = written name (J.Toml.encode shape value) in
  let n = String.length text in
  let parse () = ok name (J.Toml.Document.parse text) in
  let toml_parse () =
    match Toml.Parser.from_string text with
    | `Ok table -> table
    | `Error (e, _) -> different "%s: toml parses: %s" name e
  in
  let table = toml_parse () in
  let toml_text = Toml.Printer.string_of_table table in
  let read s = ok name (J.Toml.decode shape s) in
  (* toml keeps a table's members sorted by name, not in the document's
     order, so what it writes is the same data in another order: wiretype
     reads it, and toml reads it back as the table it parsed. *)
  ignore (read toml_text : a);
  (match Toml.Parser.from_string toml_text with
  | `Ok again when Toml.Compare.table again table = 0 -> ()
  | `Ok _ | `Error _ -> different "%s: toml writes another table" name);
  let doc = parse () in
  let edit () = written name (J.Toml.Document.write shape doc changed) in
  let edited = J.Toml.Document.to_string (edit ()) in
  if
    not
      (String.equal
         (written name (J.Toml.encode shape (read edited)))
         (written name (J.Toml.encode shape changed)))
  then different "%s: the edit reads as another value" name;
  let row group library bytes run =
    { group; document = name; library; bytes; run }
  in
  [
    row Toml_parse Wiretype n (fun () -> ignore (parse () : J.Toml.Document.t));
    row Toml_parse Toml n (fun () -> ignore (toml_parse () : Toml.Types.table));
    row Toml_read Wiretype n (fun () -> ignore (read text : a));
    row Toml_write Wiretype n (fun () ->
        ignore (written name (J.Toml.encode shape value) : string));
    row Toml_write Toml (String.length toml_text) (fun () ->
        ignore (Toml.Printer.string_of_table table : string));
    row Toml_edit Wiretype n (fun () -> ignore (edit () : J.Toml.Document.t));
  ]

let path_rows () =
  List.map
    (fun (Paths.Case { name; text; shape }) ->
      let read () = J.Json.decode ~max_problems:1 shape text in
      (match read () with
      | Ok _ -> ()
      | Error problems ->
          different "%s: %s" name (J.Problem.list_to_string problems));
      {
        group = Reader_paths;
        document = name;
        library = Wiretype;
        bytes = String.length text;
        run = (fun () -> ignore (read () : (_, J.Problem.t list) result));
      })
    Paths.cases

let all () =
  List.concat_map (fun (Typed d) -> typed_rows d) typed
  @ List.concat_map tree_rows trees
  @ [ problems_row () ]
  @ List.concat_map (fun (Toml_doc d) -> toml_rows d) tomls
  @ path_rows ()
