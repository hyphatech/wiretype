(* wiretype: reading, writing and the ready-made kinds.

   The parser's rows are JSONTestSuite's, kept in json-test-suite/ (nst/
   JSONTestSuite at 1ef36fa, its test_parsing directory, MIT): every [y_]
   file is read, every [n_] file refused, and each [i_] file -- what RFC 8259
   leaves to the implementation -- decided below with its reason. What the
   suite cannot say -- a description's problems, a bound, a union, a kind --
   is the rows after it. *)

module J = Wiretype
module P = J.Problem
module V = J.Value

(* What is written, or the line a log would say of what could not be. *)
let written shape v =
  Result.map_error J.Unwritable.to_string (J.Json.encode shape v)

let dir = "json-test-suite"

let read file =
  In_channel.with_open_bin (Filename.concat dir file) In_channel.input_all

let files prefix =
  List.sort String.compare
    (List.filter
       (fun f ->
         String.starts_with ~prefix f && Filename.check_suffix f ".json")
       (Array.to_list (Sys.readdir dir)))

let accepts text = Result.is_ok (J.Json.decode J.Value.shape text)

(* Two [y_] files the suite accepts are refused by decision: a member named
   twice, which I-JSON (RFC 7493 §2.3) forbids, because two readers that keep
   different ones read two different documents. *)
let refused_by_decision =
  [ "y_object_duplicated_key.json"; "y_object_duplicated_key_and_value.json" ]

(* What RFC 8259 leaves to the implementation, decided. A number is a double,
   so one that overflows is refused rather than read as infinity, and one
   that underflows is zero; text is UTF-8, so a byte order mark, another
   encoding, a lone surrogate and bytes that are not UTF-8 are not JSON here;
   and nesting is bounded, so 500 levels are read and 100000 are not. *)
let implementation_defined =
  [
    ("i_number_double_huge_neg_exp.json", true);
    ("i_number_huge_exp.json", false);
    ("i_number_neg_int_huge_exp.json", false);
    ("i_number_pos_double_huge_exp.json", false);
    ("i_number_real_neg_overflow.json", false);
    ("i_number_real_pos_overflow.json", false);
    ("i_number_real_underflow.json", true);
    ("i_number_too_big_neg_int.json", true);
    ("i_number_too_big_pos_int.json", true);
    ("i_number_very_big_negative_int.json", true);
    ("i_object_key_lone_2nd_surrogate.json", false);
    ("i_string_1st_surrogate_but_2nd_missing.json", false);
    ("i_string_1st_valid_surrogate_2nd_invalid.json", false);
    ("i_string_UTF-16LE_with_BOM.json", false);
    ("i_string_UTF-8_invalid_sequence.json", false);
    ("i_string_UTF8_surrogate_U+D800.json", false);
    ("i_string_incomplete_surrogate_and_escape_valid.json", false);
    ("i_string_incomplete_surrogate_pair.json", false);
    ("i_string_incomplete_surrogates_escape_valid.json", false);
    ("i_string_invalid_lonely_surrogate.json", false);
    ("i_string_invalid_surrogate.json", false);
    ("i_string_invalid_utf-8.json", false);
    ("i_string_inverted_surrogates_U+1D11E.json", false);
    ("i_string_iso_latin_1.json", false);
    ("i_string_lone_second_surrogate.json", false);
    ("i_string_lone_utf8_continuation_byte.json", false);
    ("i_string_not_in_unicode_range.json", false);
    ("i_string_overlong_sequence_2_bytes.json", false);
    ("i_string_overlong_sequence_6_bytes.json", false);
    ("i_string_overlong_sequence_6_bytes_null.json", false);
    ("i_string_truncated-utf-8.json", false);
    ("i_string_utf16BE_no_BOM.json", false);
    ("i_string_utf16LE_no_BOM.json", false);
    ("i_structure_500_nested_arrays.json", true);
    ("i_structure_UTF-8_BOM_empty_object.json", false);
  ]

let suite_rows () =
  let check expected file =
    Alcotest.(check bool) file expected (accepts (read file))
  in
  List.iter
    (fun f -> check (not (List.mem f refused_by_decision)) f)
    (files "y_");
  List.iter (check false) (files "n_");
  let decided = files "i_" in
  List.iter
    (fun f ->
      match List.assoc_opt f implementation_defined with
      | Some expected -> check expected f
      | None -> Alcotest.failf "%s is not decided" f)
    decided;
  Alcotest.(check int)
    "every i_ file is decided, and no other" (List.length decided)
    (List.length implementation_defined)

(* A number that overflows is refused, not read as infinity. *)
let overflow () =
  let code shape text =
    match J.Json.decode shape text with
    | Ok _ -> []
    | Error ps -> List.map (fun (p : P.t) -> P.code_to_string p.code) ps
  in
  List.iter
    (fun (name, expected, found) ->
      Alcotest.(check (list string)) name [ expected ] found)
    [
      ("any JSON past a double", "too_large", code J.Value.shape "1e400");
      ("an int past a double", "too_large", code J.int "1e400");
      ("an int past a double below", "too_small", code J.int "-1e400");
      ("with a fraction", "too_large", code J.int "1.0e400");
      ("an int64 past a double", "too_large", code J.int64 "1e400");
      ("an int64 past a double below", "too_small", code J.int64 "-1e400");
    ]

(* A path is one line however its names are spelt, and two paths are never
   spelt alike: a name that is not plain is written quoted. *)
let paths () =
  List.iter
    (fun (expected, at) ->
      Alcotest.(check string) expected expected (P.path at))
    [
      ("items[2].count", [ P.Member "items"; Index 2; Member "count" ]);
      ("scores.purple[name]", [ Member "scores"; Name "purple" ]);
      ("größe", [ Member "größe" ]);
      ({|["a.b"]|}, [ Member "a.b" ]);
      ("a.b", [ Member "a"; Member "b" ]);
      ({|[""].b|}, [ Member ""; Member "b" ]);
      ({|["a\nb"]|}, [ Member "a\nb" ]);
      ({|x["[0]"]|}, [ Member "x"; Member "[0]" ]);
      ({|["a b"][name]|}, [ Name "a b" ]);
      ("", []);
    ];
  (* What would end a log line, or turn the text around it, though it is
     not ASCII: each is written as JSON's escape. *)
  List.iter
    (fun (u, escaped) ->
      let b = Buffer.create 8 in
      Buffer.add_string b "a";
      Buffer.add_utf_8_uchar b (Uchar.of_int u);
      Buffer.add_string b "b";
      let name = Buffer.contents b in
      Alcotest.(check string)
        escaped
        (Printf.sprintf {|x["a%sb"]|} escaped)
        (P.path [ Member "x"; Member name ]);
      Alcotest.(check string)
        (escaped ^ " in a map's name")
        (Printf.sprintf {|["a%sb"][name]|} escaped)
        (P.path [ Name name ]))
    [
      (0x0080, {|\u0080|});
      (0x0085, {|\u0085|});
      (0x009B, {|\u009B|});
      (0x009F, {|\u009F|});
      (0x061C, {|\u061C|});
      (0x200E, {|\u200E|});
      (0x200F, {|\u200F|});
      (0x2028, {|\u2028|});
      (0x2029, {|\u2029|});
      (0x202A, {|\u202A|});
      (0x202B, {|\u202B|});
      (0x202C, {|\u202C|});
      (0x202D, {|\u202D|});
      (0x202E, {|\u202E|});
      (0x2066, {|\u2066|});
      (0x2067, {|\u2067|});
      (0x2068, {|\u2068|});
      (0x2069, {|\u2069|});
    ];
  Alcotest.(check string)
    "beside text that is not escaped" {|["\u202Egröße\n"]|}
    (P.path [ Member "\u{202E}größe\n" ]);
  Alcotest.(check string)
    "near the escaped, written as it is" "a\u{00A0}\u{2027}\u{202F}\u{2065}"
    (P.path [ Member "a\u{00A0}\u{2027}\u{202F}\u{2065}" ]);
  Alcotest.(check string)
    "from a root" "body[2]"
    (P.path ~root:"body" [ Index 2 ]);
  Alcotest.(check string)
    "a member from a root" "body.a"
    (P.path ~root:"body" [ Member "a" ]);
  match J.Json.decode J.Value.shape {|{"a\nb": 1, "a\nb": 2}|} with
  | Ok _ -> Alcotest.fail "a member given twice is refused"
  | Error ps -> (
      Alcotest.(check string)
        "one line for a log"
        {|1:13: ["a\nb"]: This member is given more than once. (repeated_member)|}
        (P.list_to_string ps);
      match
        J.Json.decode J.Value.shape "{\"a\u{2028}\": 1, \"a\u{2028}\": 2}"
      with
      | Ok _ -> Alcotest.fail "a member given twice is refused"
      | Error ps ->
          Alcotest.(check string)
            "one line for a log, whatever the line breaks are"
            {|1:11: ["a\u2028"]: This member is given more than once. (repeated_member)|}
            (P.list_to_string ps))

(* ------------------------------------------------------------------ *)
(* A description *)

type move = { x : int; y : int; note : string option; tags : string list }

let move =
  J.Object.map ~kind:"move" (fun x y note tags -> { x; y; note; tags })
  |> J.Object.mem "x" (J.int_bounded ~min:0 ~max:18 ()) ~enc:(fun m -> m.x)
  |> J.Object.mem "y" (J.int_bounded ~min:0 ~max:18 ()) ~enc:(fun m -> m.y)
  |> J.Object.opt_mem "note" (J.string_bounded ~max_length:5 ()) ~enc:(fun m ->
      m.note)
  |> J.Object.mem "tags" (J.list ~max_items:2 J.string) ~absent:[]
       ~enc:(fun m -> m.tags)
  |> J.Object.finish

let problems text shape =
  match J.Json.decode shape text with
  | Ok _ -> []
  | Error ps ->
      List.map (fun (p : P.t) -> (P.path p.at, P.code_to_string p.code)) ps

let problem = Alcotest.(pair string string)

(* ------------------------------------------------------------------ *)
(* Where a problem is in the text *)

(* Each problem's path, code and place, as [line:column] and its byte. *)
let places ?max_depth ?max_problems text shape =
  match J.Json.decode ?max_depth ?max_problems shape text with
  | Ok _ -> []
  | Error ps ->
      List.map
        (fun (p : P.t) ->
          ( P.path p.at,
            P.code_to_string p.code,
            match p.place with
            | None -> "none"
            | Some { line; column; offset } ->
                Printf.sprintf "%d:%d @%d" line column offset ))
        ps

let placed = Alcotest.(triple string string string)

type figure = Circle of { radius : float } | Square of { side : float }
[@@deriving wiretype] [@@tag "kind"]

let strict_x =
  J.Object.map (fun x -> x)
  |> J.Object.mem "x" J.int ~enc:Fun.id
  |> J.Object.error_unknown |> J.Object.finish

let places_of_values () =
  Alcotest.(check (list placed))
    "a value's problem at its first character, a count's at the bracket"
    [
      ("y", "too_large", "3:8 @19");
      ("note", "unexpected_type", "4:11 @33");
      ("tags[1]", "unexpected_type", "5:17 @52");
      ("tags", "too_many", "5:11 @46");
    ]
    (places
       "{\n\
       \  \"x\": 3,\n\
       \  \"y\": 19,\n\
       \  \"note\": 7,\n\
       \  \"tags\": [\"a\", 2, \"c\"]\n\
        }"
       move);
  Alcotest.(check (list placed))
    "a member an object lacks, at its opening brace"
    [ ("y", "required", "2:3 @3") ]
    (places "\n  {\"x\": 3}" move);
  Alcotest.(check (list placed))
    "a column in characters, an offset in bytes"
    [ ("x", "unexpected_type", "1:20 @20") ]
    (places {|{"note": "é", "x": "a", "y": 0}|} move);
  Alcotest.(check (list placed))
    "CR LF ends one line, and a CR alone another"
    [ ("y", "too_large", "3:6 @16") ]
    (places "{\r\n\"x\": 3,\r\"y\": 19}" move);
  Alcotest.(check (list placed))
    "a string too long, at its quote"
    [ ("note", "too_long", "1:26 @25") ]
    (places {|{"x": 0, "y": 0, "note": "abcdef"}|} move);
  Alcotest.(check (list placed))
    "a word no enum has, at its quote"
    [ ("", "unknown_word", "1:2 @1") ]
    (places {| "purple"|} (J.enum Fun.id [ "red"; "green" ]));
  Alcotest.(check (list placed))
    "a kind's refusal, at the text it refused"
    [ ("[0]", "malformed", "2:1 @2") ]
    (places "[\n\"not an instant\"]" (J.list J.instant));
  Alcotest.(check (list placed))
    "a tuple of the wrong length, at its bracket"
    [ ("", "too_few", "1:1 @0") ]
    (places "[1]" (J.tuple2 J.int J.int))

let places_of_names () =
  Alcotest.(check (list placed))
    "a member not described, and one given twice, at their names"
    [ ("z", "unknown_member", "2:2 @10"); ("x", "repeated_member", "2:10 @18") ]
    (places "{\"x\": 1,\n \"z\": 2, \"x\": 3}" strict_x);
  Alcotest.(check (list placed))
    "a map's key a description refuses, at its quote"
    [
      ("a[name]", "unexpected_type", "1:2 @1");
      ("2[name]", "unexpected_type", "1:10 @9");
    ]
    (places {|{"a": 1, "2": 2}|} (J.dict ~key:J.int ~value:J.int ()))

let places_of_unions () =
  Alcotest.(check (list placed))
    "a member read once its tag is found, at its value"
    [ ("radius", "unexpected_type", "1:12 @11") ]
    (places {|{"radius": "big", "kind": "circle"}|} figure_shape);
  Alcotest.(check (list placed))
    "a tag no case has, at its value"
    [ ("kind", "unknown_word", "2:9 @20") ]
    (places "{\"side\": 1,\n\"kind\": \"oval\"}" figure_shape);
  Alcotest.(check (list placed))
    "what a union's first pass found keeps its place"
    [
      ("radius", "unexpected_type", "1:30 @29");
      ("radius[1].a", "repeated_member", "1:43 @42");
    ]
    (places {|{"kind": "circle", "radius": [1, {"a": 1, "a": 2}]}|} figure_shape)

let places_of_the_rest () =
  Alcotest.(check (list placed))
    "text that is not JSON, where reading found it"
    [ ("y", "syntax", "2:7 @15") ]
    (places "{\"x\": 3,\n \"y\": }" move);
  Alcotest.(check (list placed))
    "nesting past the limit, at the value nested too deep"
    [ ("[0]", "too_deep", "1:2 @1") ]
    (places ~max_depth:1 "[[1]]" J.Value.shape);
  Alcotest.(check (list placed))
    "past the limit of problems, the last is of the whole"
    [ ("[0]", "unexpected_type", "1:2 @1"); ("", "too_many_problems", "none") ]
    (places ~max_problems:1 {|["a", "b"]|} (J.list J.int));
  let none =
    match J.of_value move (J.Value.Object [ ("x", J.Value.String "a") ]) with
    | Ok _ -> []
    | Error ps -> List.map (fun (p : P.t) -> Option.is_none p.place) ps
  in
  Alcotest.(check (list bool))
    "a value read with no text has no place" [ true; true ] none;
  let none =
    match J.of_text J.int "a" with
    | Ok _ -> []
    | Error ps -> List.map (fun (p : P.t) -> Option.is_none p.place) ps
  in
  Alcotest.(check (list bool)) "nor does one text" [ true ] none;
  Alcotest.(check string)
    "the line a log is given" "3:8: y: This must be at most 18. (too_large)"
    (match J.Json.decode move "{\n  \"x\": 3,\n  \"y\": 19}" with
    | Error [ p ] -> P.to_string p
    | Ok _ | Error _ -> "")

(* Every place is the one its offset is at, counted again by hand. *)
let places_agree =
  QCheck.Test.make ~name:"line and column are the offset's" ~count:500
    QCheck.(
      pair
        (list_small (oneof_list [ "\n"; "\r\n"; "\r"; " "; "\t" ]))
        (list_small (oneof_list [ "é"; "x"; "😀" ])))
    (fun (pieces, word) ->
      let ws = String.concat "" pieces in
      let word = String.concat "" word in
      let text = "[" ^ ws ^ "\"" ^ word ^ "\"," ^ ws ^ "\"b\"]" in
      match J.Json.decode (J.list J.int) text with
      | Ok _ -> false
      | Error ps ->
          List.for_all
            (fun (p : P.t) ->
              match p.place with
              | None -> false
              | Some { offset; line; column } ->
                  let l = ref 1 and c = ref 1 and i = ref 0 in
                  while !i < offset do
                    (match text.[!i] with
                    | '\n' ->
                        incr l;
                        c := 1
                    | '\r'
                      when !i + 1 < String.length text
                           && Char.equal text.[!i + 1] '\n' ->
                        ()
                    | '\r' ->
                        incr l;
                        c := 1
                    | ch when Char.code ch land 0xC0 = 0x80 -> ()
                    | _ -> incr c);
                    incr i
                  done;
                  !l = line && !c = column && Char.equal text.[offset] '"')
            ps)

let every_problem () =
  Alcotest.(check (list problem))
    "every problem, in document order"
    [
      ("y", "too_large");
      ("note", "unexpected_type");
      ("tags[1]", "unexpected_type");
      ("tags", "too_many");
    ]
    (problems {|{"x": 3, "y": 19, "note": 7, "tags": ["a", 2, "c"]}|} move);
  Alcotest.(check (list problem))
    "a missing member is said once the object has ended"
    [ ("y", "required") ]
    (problems {|{"x": 3}|} move);
  Alcotest.(check (list problem))
    "a string past its length, in code points"
    [ ("note", "too_long") ]
    (problems {|{"x": 0, "y": 0, "note": "éééééé"}|} move);
  Alcotest.(check (list problem))
    "five code points are five" []
    (problems {|{"x": 0, "y": 0, "note": "ééééé"}|} move);
  Alcotest.(check (list problem))
    "a member given twice"
    [ ("x", "repeated_member") ]
    (problems {|{"x": 1, "y": 2, "x": 3}|} move);
  Alcotest.(check (list problem))
    "twice, once spelt with an escape"
    [ ("x", "repeated_member") ]
    (problems {|{"x": 1, "y": 2, "\u0078": 3}|} move);
  Alcotest.(check (list problem))
    "a member it does not describe, twice"
    [ ("z", "repeated_member") ]
    (problems {|{"x": 1, "y": 2, "z": 1, "z": 2}|} move);
  Alcotest.(check (list problem))
    "a name past ASCII is read as any text"
    [ ("é", "repeated_member") ]
    (problems {|{"x": 1, "y": 2, "é": 1, "\u00e9": 2}|} move);
  Alcotest.(check (list problem))
    "a syntax error ends reading, at its place"
    [ ("tags", "syntax") ]
    (problems {|{"x": 1, "y": 2, "tags": ["a" "b"]}|} move);
  (* Text that is not JSON is that one problem alone, whatever was wrong
     before it: a value that is not JSON has no sort to be the wrong one. *)
  List.iter
    (fun (text, at) ->
      Alcotest.(check (list problem))
        (Printf.sprintf "%s is a syntax error alone" text)
        [ (at, "syntax") ]
        (problems text move))
    [
      ("nope", "");
      ("tru", "");
      ("fals", "");
      ("xyz", "");
      ({|"abc|}, "");
      ("[1,", "[1]");
      ({|{"x": nope, "y": 2}|}, "x");
      ({|{"x": "a", "y": 2, "tags": nope}|}, "tags");
      ({|{"x": 0, "y": 0, "note": {"a": 1, "a": 2}, "z": nope}|}, "z");
      ({|{"x": 0, "y": 0, "x": nope}|}, "x");
      ({|{"x": "a", "y": 2} x|}, "");
    ];
  Alcotest.(check (list problem))
    "in a list too"
    [ ("[2]", "syntax") ]
    (problems {|["a", 2, nope]|} (J.list J.string));
  Alcotest.(check (list string))
    "and nested past the limit, that one problem alone" [ "too_deep" ]
    (List.map snd
       (problems
          ({|{"x": "a", "y": 0, "note": |} ^ String.make 600 '['
         ^ String.make 600 ']' ^ "}")
          move));
  Alcotest.(check (list problem))
    "a value of the wrong sort before what is wrong inside it"
    [ ("note", "unexpected_type"); ("note.a", "repeated_member") ]
    (problems {|{"x": 0, "y": 0, "note": {"a": 1, "a": 2}}|} move);
  Alcotest.(check (list problem))
    "and not JSON inside it, a syntax error alone"
    [ ("note[1]", "syntax") ]
    (problems {|{"x": 0, "y": 0, "note": [1, nope]}|} move);
  let written_only = J.map ~print:Fun.id J.int in
  Alcotest.(check (list problem))
    "a description made only to write"
    [ ("", "malformed") ]
    (problems "1" written_only);
  Alcotest.(check (list problem))
    "and not JSON where it is read, a syntax error alone"
    [ ("", "syntax") ]
    (problems "nope" written_only)

let absent_and_null () =
  let read text =
    match J.Json.decode move text with
    | Ok m -> m.note
    | Error _ -> Some "(refused)"
  in
  Alcotest.(check (option string)) "absent" None (read {|{"x":1,"y":2}|});
  Alcotest.(check (option string))
    "null" None
    (read {|{"x":1,"y":2,"note":null}|});
  Alcotest.(check (option string))
    "given" (Some "hi")
    (read {|{"x":1,"y":2,"note":"hi"}|});
  Alcotest.(check (result string string))
    "None is left out, a default written" (Ok {|{"x":1,"y":2,"tags":[]}|})
    (written move { x = 1; y = 2; note = None; tags = [] });
  let nullable =
    J.Object.map (fun n -> n)
    |> J.Object.mem "n" (J.nullable J.int) ~enc:Fun.id
    |> J.Object.finish
  in
  Alcotest.(check (result string string))
    "a nullable member writes null" (Ok {|{"n":null}|}) (written nullable None);
  Alcotest.(check (list problem))
    "and must be there"
    [ ("n", "required") ]
    (problems "{}" nullable)

(* What it writes, it reads, wherever an option nests: a null inside a list,
   a map or an object is no null of the option around it, and a description
   of itself still being made, which no check can look into, is refused
   where a value of it would be written null for Some. *)
type bush = Leaf | Node of bush option list

let nested_options () =
  let back name shape ~equal v =
    Alcotest.(check bool)
      name true
      (match J.Json.encode shape v with
      | Ok s -> (
          match J.Json.decode shape s with
          | Ok w -> equal v w
          | Error _ -> false)
      | Error _ -> false)
  in
  let options = Option.equal Int.equal in
  let opt shape =
    J.Object.map Fun.id
    |> J.Object.opt_mem "a" shape ~enc:Fun.id
    |> J.Object.finish
  in
  back "an option in a list"
    (J.list (J.nullable J.int))
    ~equal:(List.equal options) [ None; Some 1 ];
  back "an option of a list of options"
    (J.nullable (J.list (J.nullable J.int)))
    ~equal:(Option.equal (List.equal options))
    (Some [ None ]);
  back "an optional list of options"
    (opt (J.list (J.nullable J.int)))
    ~equal:(Option.equal (List.equal options))
    (Some [ None ]);
  back "an optional map of options"
    (opt (J.dict ~key:J.string ~value:(J.nullable J.int) ()))
    ~equal:
      (Option.equal
         (List.equal (fun (a, x) (b, y) -> String.equal a b && options x y)))
    (Some [ ("a", None) ]);
  back "an option of a value of sorts that is never null"
    (J.nullable (J.any ~dec_number:J.int ~enc:(fun _ -> J.int) ()))
    ~equal:options (Some 0);
  back "any JSON, null when absent"
    (J.Object.map Fun.id
    |> J.Object.mem "a" ~absent:V.Null J.Value.shape ~enc:Fun.id
    |> J.Object.finish)
    ~equal:V.equal V.Null;
  (* Absent, null and a value, told apart: a member left out for None. *)
  let three =
    J.Object.map Fun.id
    |> J.Object.mem "a" ~absent:None ~omit:Option.is_none
         (J.map ~parse:Option.some ~print:Option.join (J.nullable J.int))
         ~enc:Fun.id
    |> J.Object.finish
  in
  List.iter
    (fun v ->
      back "absent, null and a value" three ~equal:(Option.equal options) v)
    [ None; Some None; Some (Some 1) ];
  let bush_of l = Node l and of_bush = function Node l -> l | Leaf -> [] in
  let rec bush =
    lazy
      (let array =
         J.map ~parse:bush_of ~print:of_bush (J.list (J.nullable (J.rec' bush)))
       in
       J.any ~dec_null:(J.null Leaf) ~dec_array:array
         ~enc:(function Leaf -> J.null Leaf | Node _ -> array)
         ())
  in
  back "a description of itself, where nothing is lost" (J.rec' bush)
    ~equal:( = )
    (Node [ None; Some (Node []) ]);
  Alcotest.(check (result string string))
    "and where Some would be written null"
    (Error
       "[0]: Some of this value would be written as null, which reads back as \
        None. (unspellable)")
    (written (J.rec' bush) (Node [ Some Leaf ]));
  Alcotest.(check (result string string))
    "as by an option of an option built as a shape"
    (Error
       "the value: Some of this value would be written as null, which reads \
        back as None. (unspellable)")
    (written J.Shape.(Nullable (Nullable J.int)) (Some None))

let unknown () =
  let strict =
    J.Object.map (fun a -> a)
    |> J.Object.mem "a" J.int ~enc:Fun.id
    |> J.Object.error_unknown |> J.Object.finish
  in
  Alcotest.(check (list problem))
    "skipped by default" []
    (problems {|{"x":1,"y":2,"z":{"deep":[1,2]}}|} move);
  Alcotest.(check (list problem))
    "refused when asked"
    [ ("b", "unknown_member") ]
    (problems {|{"a":1,"b":2}|} strict);
  Alcotest.(check (list problem))
    "before what is wrong inside it"
    [ ("b", "unknown_member"); ("b.c", "repeated_member") ]
    (problems {|{"a":1,"b":{"c":1,"c":2}}|} strict);
  Alcotest.(check (list problem))
    "and not JSON, a syntax error alone"
    [ ("b", "syntax") ]
    (problems {|{"a":1,"b":nope}|} strict)

(* A value, a step, and whether the value is a multiple of it: the same rows
   are kinds.test.ts's, which runs zod's multipleOf over them. *)
let multiple_rows =
  [
    ("0", 0.01, true);
    ("-19.99", 0.01, true);
    ("19.99", 0.01, true);
    ("0.3", 0.1, true);
    ("2.03", 0.07, true);
    ("0.35", 0.1, false);
    ("1e-7", 1e-8, true);
    ("10", 2.5, true);
    ("7", 2.5, false);
    ("123456789.12", 0.01, true);
    ("0.1", 0.3, false);
  ]

(* A whole number, a step, and whether the one is a multiple of the other,
   exactly: the rows of kinds.test.ts's check the schema prints for them. *)
let int_multiple_rows =
  [
    ("0", 3, true);
    ("-9", 3, true);
    ("10", 3, false);
    ("3000000000000000", 3, true);
    ("3000000000000001", 3, false);
    ("9007199254740991", 7, false);
  ]

let numbers () =
  List.iter
    (fun (text, step, expected) ->
      Alcotest.(check bool)
        (Printf.sprintf "%s a multiple of %g" text step)
        expected
        (Result.is_ok
           (J.Json.decode (J.number_bounded ~multiple_of:step ()) text)))
    multiple_rows;
  List.iter
    (fun (text, step, expected) ->
      Alcotest.(check bool)
        (Printf.sprintf "%s a multiple of %d" text step)
        expected
        (Result.is_ok (J.Json.decode (J.int_bounded ~multiple_of:step ()) text)))
    int_multiple_rows;
  let ok shape text = J.Json.decode shape text in
  Alcotest.(check (result int reject))
    "an integer past 2^53, exactly" (Ok 9007199254740993)
    (ok J.int "9007199254740993");
  Alcotest.(check (result int reject))
    "a whole number with a fraction" (Ok 2) (ok J.int "2.0");
  Alcotest.(check (result int reject))
    "with an exponent" (Ok 1000) (ok J.int "1e3");
  Alcotest.(check (result int64 reject))
    "int64 exactly" (Ok 9223372036854775807L)
    (ok J.int64 "9223372036854775807");
  (* Whether a number written with a fraction or an exponent is whole is
     read from its digits, and from 2^53 a double cannot say which whole
     number it is. *)
  List.iter
    (fun (text, expected) ->
      Alcotest.(check (result int (list problem)))
        ("int " ^ text) expected
        (Result.map_error
           (List.map (fun (p : P.t) -> (P.path p.at, P.code_to_string p.code)))
           (ok J.int text)))
    [
      ("9007199254740991.0", Ok 9007199254740991);
      ("-9007199254740991.0", Ok (-9007199254740991));
      ("12.50e1", Ok 125);
      ("-0.0", Ok 0);
      ("0e-99999999999999999999", Ok 0);
      ("1.0000000000000000001", Error [ ("", "unexpected_type") ]);
      ("1.5e-400", Error [ ("", "unexpected_type") ]);
      ("1e-99999999999999999999", Error [ ("", "unexpected_type") ]);
      ("9007199254740992.0", Error [ ("", "too_large") ]);
      ("9007199254740993.0", Error [ ("", "too_large") ]);
      ("-9007199254740993.0", Error [ ("", "too_small") ]);
      ("1e99999999999999999999", Error [ ("", "too_large") ]);
    ];
  List.iter
    (fun (text, expected) ->
      Alcotest.(check (result int64 (list problem)))
        ("int64 " ^ text) expected
        (Result.map_error
           (List.map (fun (p : P.t) -> (P.path p.at, P.code_to_string p.code)))
           (ok J.int64 text)))
    [
      ("9007199254740991.0", Ok 9007199254740991L);
      ("1.0000000000000000001", Error [ ("", "unexpected_type") ]);
      ("1.5e-400", Error [ ("", "unexpected_type") ]);
      ("9007199254740992.0", Error [ ("", "too_large") ]);
      ("9007199254740993.0", Error [ ("", "too_large") ]);
    ];
  (* A number is a double. A whole number written as digits alone must be one
     a double is exactly; with a fraction or an exponent, it is the double
     nearest it, as any fraction is. *)
  List.iter
    (fun (text, expected) ->
      Alcotest.(check (result (float 0.) (list problem)))
        ("number " ^ text) expected
        (Result.map_error
           (List.map (fun (p : P.t) -> (P.path p.at, P.code_to_string p.code)))
           (ok J.number text)))
    [
      ("9007199254740991", Ok 9007199254740991.);
      ("-9007199254740991", Ok (-9007199254740991.));
      ("9007199254740992", Ok 0x1p53);
      ("9007199254740994", Ok 9007199254740994.);
      ("9007199254740993", Error [ ("", "too_large") ]);
      ("-9007199254740993", Error [ ("", "too_small") ]);
      ("1152921504606846977", Error [ ("", "too_large") ]);
      ("10000000000000000000000", Ok 1e22);
      ("100000000000000000000000", Error [ ("", "too_large") ]);
      ("9007199254740993.0", Ok 9007199254740992.);
      ("1e20", Ok 1e20);
      ("0.1", Ok 0.1);
    ];
  Alcotest.(check (list string))
    "a whole number no double is says what holds it"
    [
      "A number cannot hold this whole number exactly; describe it as an int64.";
    ]
    (match J.Json.decode J.number "9007199254740993" with
    | Ok _ -> []
    | Error ps -> List.map (fun (p : P.t) -> p.message) ps);
  Alcotest.(check (list problem))
    "a fraction is not an integer"
    [ ("", "unexpected_type") ]
    (problems "1.5" J.int);
  Alcotest.(check (list problem))
    "nor text"
    [ ("", "unexpected_type") ]
    (problems {|"0x1F"|} J.int);
  Alcotest.(check (list problem))
    "past an int"
    [ ("", "too_large") ]
    (problems "4611686018427387904" J.int);
  Alcotest.(check (list problem))
    "a multiple"
    [ ("", "not_a_multiple") ]
    (problems "7" (J.int_bounded ~multiple_of:5 ()));
  Alcotest.(check (list problem))
    "greater than, exclusively"
    [ ("", "too_small") ]
    (problems "0" (J.number_bounded ~above:0. ()));
  Alcotest.(check (list problem))
    "null is not a number"
    [ ("", "unexpected_type") ]
    (problems "null" J.number)

let strings () =
  Alcotest.(check (result string reject))
    "escapes and a surrogate pair" (Ok "a\"\\/\b\012\n\r\t\xf0\x9d\x84\x9e")
    (J.Json.decode J.string {|"a\"\\\/\b\f\n\r\t𝄞"|});
  Alcotest.(check (list problem))
    "a lone surrogate"
    [ ("", "syntax") ]
    (problems {|"\ud800"|} J.string);
  Alcotest.(check (list problem))
    "bytes that are not UTF-8"
    [ ("", "syntax") ]
    (problems "\"\xff\"" J.string);
  Alcotest.(check (list problem))
    "a raw control character"
    [ ("", "syntax") ]
    (problems "\"a\nb\"" J.string);
  Alcotest.(check (result reject string))
    "a bad escape is said at its first digit"
    (Error
       "1:4: the document: This is not JSON: a hexadecimal digit was expected \
        at byte 3, and 'Z' was found. (syntax)")
    (Result.map_error P.list_to_string (J.Json.decode J.string {|"\uZZZZ"|}));
  let said text =
    Result.map_error P.list_to_string (J.Json.decode J.string text)
  in
  Alcotest.(check (result reject string))
    "a lone low surrogate is said at its escape"
    (Error
       "1:2: the document: This is not JSON: \\uDC00 at byte 1 is a low \
        surrogate, and a high one must come before it. (syntax)")
    (said {|"\udc00"|});
  Alcotest.(check (result reject string))
    "and a high one's partner that is none at its own"
    (Error
       "1:8: the document: This is not JSON: \\u0041 at byte 7 is no low \
        surrogate, and one must come after a high one. (syntax)")
    (said {|"\ud800\u0041"|})

let nesting () =
  let deep n = String.make n '[' ^ String.make n ']' in
  Alcotest.(check bool)
    "512 levels" true
    (Result.is_ok (J.Json.decode J.Value.shape (deep 512)));
  let said ?max_depth text =
    Result.map ignore
      (Result.map_error (List.map P.to_string)
         (J.Json.decode ?max_depth J.Value.shape text))
  in
  let first n = String.concat "" (List.init n (fun _ -> "[0]")) in
  (* A log keeps the place a document went deep, never the whole way down. *)
  Alcotest.(check (result unit (list string)))
    "513 are too deep, said where they start"
    (Error
       [
         "1:513: " ^ first 16
         ^ ": This is nested more than 512 deep, 496 levels below here. \
            (too_deep)";
       ])
    (said (deep 513));
  Alcotest.(check (result unit (list string)))
    "at the ceiling, the same"
    (Error
       [
         "1:10001: " ^ first 16
         ^ ": This is nested more than 10000 deep, 9984 levels below here. \
            (too_deep)";
       ])
    (said ~max_depth:max_int (deep 10_001));
  Alcotest.(check (result unit (list string)))
    "a path as short as that is whole"
    (Error
       [
         "1:17: " ^ first 16 ^ ": This is nested more than 16 deep. (too_deep)";
       ])
    (said ~max_depth:16 (deep 17));
  Alcotest.(check (result unit (list string)))
    "and one longer is not"
    (Error
       [
         "1:18: " ^ first 16
         ^ ": This is nested more than 17 deep, 1 level below here. (too_deep)";
       ])
    (said ~max_depth:17 (deep 18));
  Alcotest.(check (list string))
    "a limit given past the ceiling is the ceiling" [ "too_deep" ]
    (match J.Json.decode ~max_depth:max_int J.Value.shape (deep 1_000_000) with
    | Ok _ -> []
    | Error ps ->
        List.map (fun (p : J.Problem.t) -> J.Problem.code_to_string p.code) ps);
  Alcotest.(check (result unit (list string)))
    "a limit below none is none"
    (Error [ "1:1: the document: This is nested more than 0 deep. (too_deep)" ])
    (Result.map ignore
    @@ Result.map_error (List.map P.to_string)
         (J.Json.decode ~max_depth:(-1) J.Value.shape "[]"));
  Alcotest.(check bool)
    "and reads a scalar" true
    (Result.is_ok (J.Json.decode ~max_depth:min_int J.Value.shape "1"))

(* However many problems a document has, what is said of them is bounded:
   reading stops past the limit, and says it did. *)
let many_problems () =
  let bad n = "[" ^ String.concat "," (List.init n (fun _ -> {|"x"|})) ^ "]" in
  let said ?max_problems shape text =
    match J.Json.decode ?max_problems shape text with
    | Ok _ -> []
    | Error ps ->
        List.map (fun (p : P.t) -> (P.path p.at, P.code_to_string p.code)) ps
  in
  let items n =
    List.init n (fun i -> (Printf.sprintf "[%d]" i, "unexpected_type"))
  in
  let more = ("", "too_many_problems") in
  let body = bad 250_000 in
  Alcotest.(check int) "a body of a megabyte" 1_000_001 (String.length body);
  Alcotest.(check (list problem))
    "a hundred, unless given, and one saying there were more"
    (items 100 @ [ more ])
    (said (J.list J.int) body);
  Alcotest.(check (list problem))
    "as many as given"
    (items 3 @ [ more ])
    (said ~max_problems:3 (J.list J.int) body);
  Alcotest.(check (list problem))
    "exactly as many is all of them" (items 3)
    (said ~max_problems:3 (J.list J.int) (bad 3));
  Alcotest.(check (list problem))
    "none, and that there were some" [ more ]
    (said ~max_problems:0 (J.list J.int) (bad 1));
  Alcotest.(check (list problem))
    "below none is none" [ more ]
    (said ~max_problems:(-1) (J.list J.int) (bad 1));
  Alcotest.(check (list problem))
    "and none when there are none" []
    (said ~max_problems:0 (J.list J.int) "[1]");
  Alcotest.(check (list problem))
    "past the limit, what follows is not read"
    (items 2 @ [ more ])
    (said ~max_problems:2 (J.list J.int) {|["x","x","x",nope]|});
  let at = List.map (fun (p, c) -> ("items" ^ p, c)) in
  let listed =
    J.Object.Case.map "listed"
      (J.Object.map Fun.id
      |> J.Object.mem "items" (J.list J.int) ~enc:Fun.id
      |> J.Object.finish)
      ~dec:Fun.id
  in
  let union =
    J.Object.map Fun.id
    |> J.Object.case_mem "type" J.string ~enc:Fun.id
         ~enc_case:(J.Object.Case.value listed)
         [ J.Object.Case.make listed ]
    |> J.Object.finish
  in
  Alcotest.(check (list problem))
    "in a union's member, read after its tag"
    (at (items 3) @ [ more ])
    (said ~max_problems:3 union
       ({|{"items":|} ^ bad 1000 ^ {|,"type":"listed"}|}));
  let repeated n =
    "{" ^ String.concat "," (List.init n (fun _ -> {|"x":1|})) ^ "}"
  in
  Alcotest.(check (list problem))
    "in a member a union reads past, the first found"
    [
      ("z.x", "repeated_member");
      ("z.x", "repeated_member");
      ("z.x", "repeated_member");
      more;
    ]
    (said ~max_problems:3
       (J.Object.map Fun.id
       |> J.Object.case_mem "type" J.string ~enc:Fun.id
            ~enc_case:(J.Object.Case.value listed)
            [ J.Object.Case.make listed ]
       |> J.Object.error_unknown |> J.Object.finish)
       ({|{"type":"listed","items":[],"z":|} ^ repeated 1000 ^ "}"));
  let names n =
    "{"
    ^ String.concat "," (List.init n (fun i -> Printf.sprintf {|"a%d":1|} i))
    ^ "}"
  in
  Alcotest.(check (list problem))
    "in a map's names"
    (List.init 3 (fun i -> (Printf.sprintf "a%d[name]" i, "malformed"))
    @ [ more ])
    (said ~max_problems:3
       (J.dict ~key:(J.uuid ()) ~value:J.int ())
       (names 1000))

type colour = Black | White

let colour =
  J.enum ~kind:"colour"
    (function Black -> "black" | White -> "white")
    [ Black; White ]

let enums () =
  Alcotest.(check (result string string))
    "written as its word" (Ok {|"white"|}) (written colour White);
  Alcotest.(check (list problem))
    "a word it does not have"
    [ ("", "unknown_word") ]
    (problems {|"red"|} colour)

(* A move is [{"pass": true}], or a point with [pass] left out. *)
type play = Pass | Play of int * int

let point =
  J.Object.map (fun row col -> (row, col))
  |> J.Object.mem "row" J.int ~enc:fst
  |> J.Object.mem "col" J.int ~enc:snd
  |> J.Object.finish

let passed =
  J.Object.Case.map true
    (J.Object.map () |> J.Object.finish)
    ~dec:(fun () -> Pass)

let played = J.Object.Case.map false point ~dec:(fun (r, c) -> Play (r, c))

type turn = { by : string; play : play }

let turn =
  J.Object.map ~kind:"turn" (fun by play -> { by; play })
  |> J.Object.mem "by" J.string ~enc:(fun t -> t.by)
  |> J.Object.case_mem "pass" J.bool ~absent:false ~omit:not
       ~enc:(fun t -> t.play)
       ~enc_case:(function
         | Pass -> J.Object.Case.value passed ()
         | Play (r, c) -> J.Object.Case.value played (r, c))
       J.Object.Case.[ make passed; make played ]
  |> J.Object.finish

let unions () =
  let read text = Result.map (fun t -> t.play) (J.Json.decode turn text) in
  let equal a b =
    match (a, b) with
    | Pass, Pass -> true
    | Play (r, c), Play (r', c') -> r = r' && c = c'
    | (Pass | Play _), _ -> false
  in
  let pp ppf = function
    | Pass -> Format.pp_print_string ppf "pass"
    | Play (r, c) -> Format.fprintf ppf "(%d,%d)" r c
  in
  let play = Alcotest.testable pp equal in
  Alcotest.(check (result play reject))
    "the tag after what it decides"
    (Ok (Play (3, 4)))
    (read {|{"row":3,"by":"b","col":4}|});
  Alcotest.(check (result play reject))
    "a tag that is there" (Ok Pass)
    (read {|{"by":"w","pass":true}|});
  Alcotest.(check (list problem))
    "a case's missing member"
    [ ("col", "required") ]
    (problems {|{"by":"b","row":1}|} turn);
  Alcotest.(check (list problem))
    "a tag no case has"
    [ ("pass", "unknown_word") ]
    (problems {|{"by":"b","pass":"yes"}|} turn);
  Alcotest.(check (result string string))
    "the tag first, then the rest" (Ok {|{"pass":true,"by":"w"}|})
    (written turn { by = "w"; play = Pass });
  Alcotest.(check (result string string))
    "a tag left out when it may be" (Ok {|{"by":"b","row":1,"col":2}|})
    (written turn { by = "b"; play = Play (1, 2) });
  let note =
    J.Object.Case.map "note"
      (J.Object.map Fun.id
      |> J.Object.mem "data" J.Value.shape ~enc:Fun.id
      |> J.Object.error_unknown |> J.Object.finish)
      ~dec:Fun.id
  in
  let event =
    J.Object.map Fun.id
    |> J.Object.case_mem "type" J.string ~enc:Fun.id
         ~enc_case:(J.Object.Case.value note)
         [ J.Object.Case.make note ]
    |> J.Object.finish
  in
  Alcotest.(check (list problem))
    "a member given twice inside a case's member, said once"
    [ ("data.x", "repeated_member") ]
    (problems {|{"type":"note","data":{"x":1,"x":2}}|} event);
  Alcotest.(check (list problem))
    "and inside a member nobody describes, said once, after it"
    [ ("z", "unknown_member"); ("z.x", "repeated_member") ]
    (problems {|{"type":"note","data":1,"z":{"x":1,"x":2}}|} event);
  Alcotest.(check (list problem))
    "a member nobody describes that is not JSON, a syntax error alone"
    [ ("z", "syntax") ]
    (problems {|{"type":"note","data":1,"z":nope}|} event);
  Alcotest.(check (list problem))
    "and whatever was wrong before it, as in a plain object"
    [ ("by", "syntax") ]
    (problems {|{"type":"note","data":{"x":1,"x":2},"by":nope}|} event);
  Alcotest.(check (list problem))
    "a case that refuses a member it does not describe"
    [ ("z", "unknown_member") ]
    (problems {|{"type":"note","data":1,"z":2}|} event);
  Alcotest.(check (list problem))
    "a case's member given twice"
    [ ("data", "repeated_member") ]
    (problems {|{"type":"note","data":1,"data":2}|} event);
  Alcotest.(check (list problem))
    "the tag given twice"
    [ ("type", "repeated_member") ]
    (problems {|{"type":"note","type":"note","data":1}|} event);
  Alcotest.(check (list problem))
    "the tag given twice, the second unlike the first"
    [ ("type", "repeated_member") ]
    (problems {|{"type":"note","data":1,"type":"x"}|} event);
  (* Each member was said again with every problem before it, which took
     40,000 members to 23 seconds. What reading allocates counts the work,
     the same on any machine: twice the members is twice as much. *)
  let allocated n =
    let many =
      {|{"type":"note","data":1|}
      ^ String.concat "" (List.init n (fun _ -> {|,"z":1|}))
      ^ "}"
    in
    let before = Gc.allocated_bytes () in
    let found =
      match J.Json.decode ~max_problems:n event many with
      | Ok _ -> 0
      | Error ps -> List.length ps
    in
    let after = Gc.allocated_bytes () in
    Alcotest.(check int) "every member nobody describes" n found;
    after -. before
  in
  let few = allocated 2_000 and many = allocated 4_000 in
  Alcotest.(check bool)
    (Printf.sprintf "read in linear time: %.0f bytes, then %.0f" few many)
    true
    (many < 2.5 *. few)

(* A description that can mean nothing is refused where it is built. *)
(* A value read and written through any JSON, a tuple of four, an object
   that is only written, and the small pieces a caller writing JSON by hand
   reaches for. *)
(* ------------------------------------------------------------------ *)
(* Any JSON, its integers exact *)

(* Each value's constructor and contents, so [Int 1L] and [Number 1.], which
   [Value.equal] holds equal, are told apart. *)
let rec kind = function
  | V.Null -> "null"
  | V.Bool b -> Printf.sprintf "bool %b" b
  | V.Int n -> "int " ^ Int64.to_string n
  | V.Number f -> Printf.sprintf "number %.17g" f
  | V.String s -> "string " ^ s
  | (V.Date_time _ | V.Date _ | V.Time _) as v -> "date " ^ V.to_string v
  | V.Array items -> "[" ^ String.concat "; " (List.map kind items) ^ "]"
  | V.Object members ->
      "{"
      ^ String.concat "; " (List.map (fun (n, v) -> n ^ ": " ^ kind v) members)
      ^ "}"

let read_kind text =
  match J.Json.decode J.Value.shape text with
  | Ok v -> kind v
  | Error ps -> P.list_to_string ps

let exact_integers () =
  Alcotest.(check string)
    "a whole number 64 bits hold is an Int, and any other a Number"
    "[int 1; number -0; int 0; number 1.5; int 9223372036854775807; int \
     -9223372036854775808; number 9.2233720368547758e+18; number 100; number \
     10; int 9007199254740993]"
    (read_kind
       "[1, -0, 0, 1.5, 9223372036854775807, -9223372036854775808, \
        9223372036854775808, 1e2, 10.0, 9007199254740993]");
  Alcotest.(check (result int64 (list string)))
    "of_value reads an Int past 2^53 exactly" (Ok 9007199254740993L)
    (Result.map_error
       (List.map (fun (p : P.t) -> P.code_to_string p.code))
       (J.of_value J.int64 (V.Int 9007199254740993L)));
  Alcotest.(check (result int (list string)))
    "and refuses one past an int" (Error [ "too_large" ])
    (Result.map_error
       (List.map (fun (p : P.t) -> P.code_to_string p.code))
       (J.of_value J.int (V.Int Int64.max_int)));
  Alcotest.(check string)
    "to_value writes an integer as an Int" "int 9007199254740993"
    (match J.to_value J.int64 9007199254740993L with
    | Ok v -> kind v
    | Error u -> J.Unwritable.to_string u);
  Alcotest.(check string)
    "and an Int is written as its digits" "[9223372036854775807,-1]"
    (V.to_string (V.Array [ V.Int Int64.max_int; V.Int (-1L) ]));
  Alcotest.(check (list bool))
    "Int and Number are equal where they are one number"
    [ true; false; false; true; true ]
    [
      V.equal (V.Int 1L) (V.Number 1.);
      V.equal (V.Int 9007199254740993L) (V.Number 9007199254740992.);
      V.equal (V.Number 0.5) (V.Int 0L);
      V.equal (V.Int 0L) (V.Number (-0.));
      V.equal (V.Number 1e300) (V.Number 1e300);
    ]

let dates_and_times () =
  let date y m d = Option.is_some (V.Date.v ~year:y ~month:m ~day:d) in
  Alcotest.(check (list bool))
    "a date is one the calendar has"
    [ true; true; false; true; false; false; false; true; false ]
    [
      date 2024 2 29;
      date 2000 2 29;
      date 1900 2 29;
      date 0 1 1;
      date 10000 1 1;
      date 2026 13 1;
      date 2026 4 31;
      date 9999 12 31;
      date 2026 1 0;
    ];
  let time h m s ns =
    Option.is_some (V.Time.v ~hour:h ~minute:m ~second:s ~nanosecond:ns)
  in
  Alcotest.(check (list bool))
    "a time is one a clock shows, a leap second too"
    [ true; true; false; false; false; true; false ]
    [
      time 0 0 0 0;
      time 23 59 60 0;
      time 24 0 0 0;
      time 12 60 0 0;
      time 12 0 61 0;
      time 12 0 0 999_999_999;
      time 12 0 0 1_000_000_000;
    ];
  let some = function Some x -> x | None -> Alcotest.fail "not built" in
  let d = some (V.Date.v ~year:1979 ~month:5 ~day:27) in
  let t =
    some (V.Time.v ~hour:7 ~minute:32 ~second:0 ~nanosecond:999_000_000)
  in
  let at offset_minutes = V.Date_time.v ~date:d ~time:t ~offset_minutes in
  Alcotest.(check (list bool))
    "an offset is within a day"
    [ true; true; true; false; false ]
    (List.map Option.is_some
       [
         at None;
         at (Some (-(23 * 60) - 59));
         at (Some 0);
         at (Some (24 * 60));
         at (Some (-(24 * 60)));
       ]);
  Alcotest.(check string)
    "written in JSON as their RFC 3339 text"
    {|["1979-05-27T07:32:00.999-07:00","1979-05-27T07:32:00.999Z","1979-05-27T07:32:00.999","1979-05-27","07:32:00.999","00:00:00.000000001"]|}
    (V.to_string
       (V.Array
          [
            V.Date_time (some (at (Some (-420))));
            V.Date_time (some (at (Some 0)));
            V.Date_time (some (at None));
            V.Date d;
            V.Time t;
            V.Time (some (V.Time.v ~hour:0 ~minute:0 ~second:0 ~nanosecond:1));
          ]));
  Alcotest.(check (list bool))
    "equal as written: an offset is part of it" [ true; false; false ]
    [
      V.equal
        (V.Date_time (some (at (Some 60))))
        (V.Date_time (some (at (Some 60))));
      V.equal
        (V.Date_time (some (at (Some 60))))
        (V.Date_time (some (at (Some 0))));
      V.equal (V.Date d) (V.String "1979-05-27");
    ];
  Alcotest.(check (result (triple int int int) (list string)))
    "of_value reads a Date by date"
    (Ok (1979, 5, 27))
    (Result.map_error
       (List.map (fun (p : P.t) -> P.code_to_string p.code))
       (J.of_value J.date (V.Date d)))

(* What any value holds as a date-time is the instant wiretype reads, to its
   millisecond, wherever the offset puts it. *)
let date_times_are_instants =
  let gen =
    QCheck.Gen.(
      map
        (fun ((y, m, d), (h, mi, s, ns), off) ->
          match
            ( V.Date.v ~year:y ~month:m ~day:d,
              V.Time.v ~hour:h ~minute:mi ~second:s ~nanosecond:ns )
          with
          | Some date, Some time ->
              V.Date_time.v ~date ~time ~offset_minutes:(Some off)
          | _ -> None)
        (triple
           (triple (int_range 1 9998) (int_range 1 12) (int_range 1 31))
           (quad (int_range 0 23) (int_range 0 59) (int_range 0 59)
              (int_bound 999_999_999))
           (int_range (-1439) 1439)))
  in
  QCheck.Test.make ~name:"a date-time read as an instant is that instant"
    ~count:1000
    (QCheck.make
       ~print:(function
         | Some t -> V.to_string (V.Date_time t) | None -> "not a date")
       gen)
    (function
      | None -> QCheck.assume_fail ()
      | Some (t : V.Date_time.t) -> (
          let ms = t.time.nanosecond / 1_000_000 in
          let read = J.of_value J.instant (V.Date_time t) in
          match
            Ptime.of_date_time
              ( (t.date.year, t.date.month, t.date.day),
                ( (t.time.hour, t.time.minute, t.time.second),
                  Option.value ~default:0 t.offset_minutes * 60 ) )
          with
          | None -> Result.is_error read
          | Some p -> (
              let millis =
                Ptime.Span.v (0, Int64.mul (Int64.of_int ms) 1_000_000_000L)
              in
              match (Ptime.add_span p millis, read) with
              | Some e, Ok r -> Ptime.equal e r
              | None, Error _ -> true
              | _ -> false)))

let every_int64 =
  QCheck.Test.make ~name:"any 64-bit integer reads back as itself" ~count:1000
    QCheck.int64 (fun n ->
      String.equal (read_kind (Int64.to_string n)) ("int " ^ Int64.to_string n))

(* A number written reads back as itself, its whole numbers past 2^53
   among them; and digits are read where a double is them exactly, as an
   int64 says it is. *)
let exact_numbers =
  let doubles =
    QCheck.(
      oneof
        [
          float;
          map
            (fun (m, k) -> Float.ldexp (Float.of_int m) k)
            (pair
               (int_range (-(1 lsl 53) + 1) ((1 lsl 53) - 1))
               (int_range 0 970));
        ])
  in
  [
    QCheck.Test.make ~name:"a number written reads back as itself" ~count:2000
      doubles (fun f ->
        QCheck.assume (Float.is_finite f);
        match J.Json.encode J.number f with
        | Error _ -> false
        | Ok text -> (
            match J.Json.decode J.number text with
            | Ok g -> Float.equal f g
            | Error _ -> false));
    QCheck.Test.make ~name:"digits read where a double is them exactly"
      ~count:2000
      QCheck.(
        oneof
          [
            int64;
            map
              (fun n -> Int64.add 9007199254740992L (Int64.of_int n))
              (int_range (-4) 1000);
          ])
      (fun n ->
        let exact = V.equal (V.Int n) (V.Number (Int64.to_float n)) in
        match J.Json.decode J.number (Int64.to_string n) with
        | Ok f -> exact && Float.equal f (Int64.to_float n)
        | Error _ -> not exact);
  ]

(* Every integer is written in its decimal digits, as the standard library
   spells it: the writer makes them itself, so the two are held alike at
   every width, the ends included. *)
let integers_written =
  let written shape v =
    match J.Json.encode shape v with
    | Ok s -> s
    | Error u -> J.Unwritable.to_string u
  in
  let ints =
    QCheck.(
      oneof
        [
          int;
          int_small;
          oneof_list [ 0; 9; 10; -1; -10; Int.max_int; Int.min_int ];
        ])
  and int64s =
    QCheck.(
      oneof
        [
          int64;
          map Int64.of_int int_small;
          oneof_list
            [
              0L;
              9L;
              -9L;
              10L;
              -10L;
              Int64.max_int;
              Int64.min_int;
              Int64.of_int Int.max_int;
              Int64.of_int Int.min_int;
              Int64.succ (Int64.of_int Int.max_int);
              Int64.pred (Int64.of_int Int.min_int);
            ];
        ])
  in
  [
    QCheck.Test.make ~name:"an int is written as string_of_int spells it"
      ~count:2000 ints (fun n ->
        String.equal (written J.int n) (string_of_int n)
        && String.equal
             (written J.number (Float.of_int (n asr 11)))
             (string_of_int (n asr 11)));
    QCheck.Test.make ~name:"an int64 is written as Int64.to_string spells it"
      ~count:2000 int64s (fun n ->
        String.equal (written J.int64 n) (Int64.to_string n)
        && String.equal
             (written J.Value.shape (J.Value.Int n))
             (Int64.to_string n));
  ]

(* Text is written as Text.quote spells it where it is UTF-8, as a value, a
   member's name and a map's key alike, and refused where it is not, at its
   place: what the writer checks it checks as the standard library does. *)
let texts_checked =
  let gen =
    QCheck.Gen.(
      let piece =
        oneof_weighted
          [
            (4, string_size ~gen:printable (int_range 0 6));
            ( 2,
              oneof_list
                [ "é"; "😀"; "\u{FFFF}"; "\u{10FFFF}"; "\"\\\n\t\x01\x7F" ] );
            (1, map (String.make 1) char);
            ( 1,
              oneof_list
                [
                  "\xC0\x80";
                  "\xED\xA0\x80";
                  "\xF4\x90\x80\x80";
                  "\xE2\x82";
                  "\x80";
                  "\xFF";
                ] );
          ]
      in
      map (String.concat "") (list_size (int_range 0 5) piece))
  in
  QCheck.Test.make
    ~name:"text is written quoted where it is UTF-8, refused where not"
    ~count:3000 (QCheck.make ~print:String.escaped gen) (fun s ->
      let valid = String.is_valid_utf_8 s in
      let expect wanted = function
        | Ok w -> valid && String.equal w wanted
        | Error (u : J.Unwritable.t) ->
            (not valid) && u.code = J.Unwritable.Not_utf8
      in
      let q = J.Text.quote s in
      expect q (J.Json.encode J.string s)
      && expect
           ("{" ^ q ^ ":null}")
           (J.Json.encode J.Value.shape (J.Value.Object [ (s, J.Value.Null) ]))
      && expect
           ("{" ^ q ^ ":1}")
           (J.Json.encode (J.dict ~key:J.string ~value:J.int ()) [ (s, 1) ])
      && expect ("[" ^ q ^ "]") (J.Json.encode (J.list J.string) [ s ]))

(* A value written while another is being written -- by a print function
   that writes JSON of its own -- and values written on several domains at
   once are each written whole. *)
let written_within_writing () =
  let inner = J.list J.int in
  let outer =
    J.map
      ~print:(fun l ->
        match J.Json.encode inner l with
        | Ok s -> s
        | Error u -> J.Unwritable.to_string u)
      J.string
  in
  Alcotest.(check (result string string))
    "the inner whole, then the outer" (Ok {|["[1,2,3]","[4]"]|})
    (Result.map_error J.Unwritable.to_string
       (J.Json.encode (J.list outer) [ [ 1; 2; 3 ]; [ 4 ] ]));
  let big = List.init 100_000 Fun.id in
  let expected n = "[" ^ String.concat "," (List.init n string_of_int) ^ "]" in
  let each n () =
    List.for_all
      (fun k ->
        let l = List.init ((k * 7 mod 50) + n) Fun.id in
        match J.Json.encode inner l with
        | Ok s -> String.equal s (expected (List.length l))
        | Error _ -> false)
      (List.init 300 Fun.id)
    && (match J.Json.encode inner big with
      | Ok s -> String.length s > 500_000
      | Error _ -> false)
    && J.Json.encode inner [ n ] = Ok ("[" ^ string_of_int n ^ "]")
  in
  let domains = List.init 4 (fun n -> Domain.spawn (each n)) in
  Alcotest.(check (list bool))
    "every domain wrote each whole" [ true; true; true; true ]
    (List.map Domain.join domains)

(* ------------------------------------------------------------------ *)
(* Written with an indent *)

let indented () =
  let indent2 shape v =
    match J.Json.encode ~indent:2 shape v with
    | Ok s -> s
    | Error u -> J.Unwritable.to_string u
  in
  Alcotest.(check string)
    "a line a member, two spaces a level"
    "{\n\
    \  \"x\": 1,\n\
    \  \"y\": 2,\n\
    \  \"note\": \"a\",\n\
    \  \"tags\": [\n\
    \    \"p\",\n\
    \    \"q\"\n\
    \  ]\n\
     }"
    (indent2 move { x = 1; y = 2; note = Some "a"; tags = [ "p"; "q" ] });
  Alcotest.(check string)
    "an empty list and object stay on their line" "[\n  [],\n  {}\n]"
    (indent2 (J.tuple2 (J.list J.int) J.Value.shape) ([], V.Object []));
  Alcotest.(check string)
    "text is never indented, whatever it holds"
    "{\n  \"a,{[\": \"x\\\":[1, 2]\\\\\"\n}"
    (indent2 J.Value.shape (V.Object [ ("a,{[", V.String "x\":[1, 2]\\") ]));
  Alcotest.(check string) "a scalar alone is itself" "3" (indent2 J.int 3);
  Alcotest.(check (result string string))
    "an indent past 10 is 10, as JavaScript's JSON.stringify has it"
    (Ok ("[\n" ^ String.make 10 ' ' ^ "1\n]"))
    (Result.map_error J.Unwritable.to_string
       (J.Json.encode ~indent:max_int (J.list J.int) [ 1 ]));
  let written indent =
    match
      J.Json.encode ?indent move { x = 1; y = 2; note = None; tags = [ "p" ] }
    with
    | Ok s -> s
    | Error u -> J.Unwritable.to_string u
  in
  Alcotest.(check (list string))
    "an indent below 1 is minified"
    [ written None; written None ]
    [ written (Some 0); written (Some (-3)) ]

let indented_means_the_same =
  let gen =
    QCheck.Gen.(
      sized
      @@ fix (fun self n ->
          if n <= 0 then
            oneof
              [
                return V.Null;
                map (fun b -> V.Bool b) bool;
                map (fun i -> V.Int i) int64;
                map
                  (fun s -> V.String s)
                  (string_size ~gen:printable (int_bound 6));
              ]
          else
            oneof
              [
                map
                  (fun l -> V.Array l)
                  (list_size (int_bound 4) (self (n / 2)));
                map
                  (fun l ->
                    V.Object
                      (List.sort_uniq
                         (fun (a, _) (b, _) -> String.compare a b)
                         l))
                  (list_size (int_bound 4)
                     (pair
                        (string_size ~gen:printable (int_bound 4))
                        (self (n / 2))));
              ]))
  in
  QCheck.Test.make ~name:"what is indented reads as what is not" ~count:500
    (QCheck.make
       ~print:(fun (v, indent) ->
         Printf.sprintf "%d: %s" indent (V.to_string v))
       QCheck.Gen.(pair gen (int_range 1 8)))
    (fun (v, indent) ->
      match
        (J.Json.encode J.Value.shape v, J.Json.encode ~indent J.Value.shape v)
      with
      | Ok flat, Ok wide -> (
          match
            (J.Json.decode J.Value.shape flat, J.Json.decode J.Value.shape wide)
          with
          | Ok a, Ok b -> String.equal (kind a) (kind b)
          | _ -> false)
      | _ -> false)

let values () =
  let m = { x = 1; y = 2; note = None; tags = [ "a" ] } in
  (match J.to_value move m with
  | Error e -> Alcotest.fail (J.Unwritable.to_string e)
  | Ok v -> (
      Alcotest.(check string)
        "as the JSON it is written as" {|{"x":1,"y":2,"tags":["a"]}|}
        (V.to_string v);
      Alcotest.(check (option string))
        "a member found" (Some {|["a"]|})
        (Option.map V.to_string (V.find "tags" v));
      Alcotest.(check (option string))
        "and one that is not there" None
        (Option.map V.to_string (V.find "note" v));
      match J.of_value move v with
      | Ok back -> Alcotest.(check int) "and read back" 2 back.y
      | Error ps -> Alcotest.fail (P.list_to_string ps)));
  Alcotest.(check (list problem))
    "read from a value, every problem"
    [ ("x", "too_large") ]
    (match
       J.of_value move (V.Object [ ("x", V.Number 19.); ("y", V.Number 0.) ])
     with
    | Ok _ -> []
    | Error ps ->
        List.map (fun (p : P.t) -> (P.path p.at, P.code_to_string p.code)) ps);
  let four = J.tuple4 J.int J.string J.bool J.number in
  Alcotest.(check (result string string))
    "a tuple of four" (Ok {|[1,"a",true,2.5]|})
    (written four (1, "a", true, 2.5));
  Alcotest.(check (list problem))
    "of another length"
    [ ("", "too_few") ]
    (problems {|[1,"a",true]|} four);
  let sent = J.Object.(enc_only () |> mem "a" J.int ~enc:Fun.id |> finish) in
  Alcotest.(check (result string string))
    "an object only written" (Ok {|{"a":1}|}) (written sent 1);
  Alcotest.(check (list problem))
    "and never read"
    [ ("", "malformed") ]
    (problems {|{"a":1}|} sent);
  Alcotest.(check string)
    "text quoted as a document has it" {|"a\u0001\"b\u007F"|}
    (J.Text.quote "a\x01\"b\x7f");
  Alcotest.(check (list problem))
    "a limit of none"
    [ ("", "too_deep") ]
    (match J.Json.decode ~max_depth:0 J.Value.shape "[]" with
    | Ok _ -> []
    | Error ps ->
        List.map (fun (p : P.t) -> (P.path p.at, P.code_to_string p.code)) ps);
  Alcotest.(check bool)
    "but a scalar" true
    (Result.is_ok (J.Json.decode ~max_depth:0 J.Value.shape "1"));
  Alcotest.(check bool)
    "a limit of two" true
    (Result.is_ok (J.Json.decode ~max_depth:2 J.Value.shape "[[]]")
    && Result.is_error (J.Json.decode ~max_depth:2 J.Value.shape "[[[]]]"))

type nest = Nest of nest list

let names () =
  let rec nest =
    lazy
      (J.map
         ~parse:(fun l -> Nest l)
         ~print:(fun (Nest l) -> l)
         (J.list (J.rec' nest)))
  in
  List.iter
    (fun (expected, name) -> Alcotest.(check string) expected expected name)
    [
      ("integer", J.name J.int);
      ("list of string or null", J.name (J.list (J.nullable J.string)));
      ("map of uuid", J.name (J.dict ~key:J.string ~value:(J.uuid ()) ()));
      ("colour", J.name colour);
      ("list of itself", J.name (J.rec' nest));
    ]

(* A chain of descriptions of themselves with nothing between, as the
   deriver writes an option of a type of its own group. *)
type chain = links option
and links = { next : chain } [@@deriving wiretype]

let only_itself () =
  let read name shape text expected =
    Alcotest.(check (result int string))
      name expected
      (Result.map_error P.list_to_string (J.Json.decode shape text))
  in
  let write name shape v expected =
    Alcotest.(check (result string string)) name expected (written shape v)
  in
  (* Each comes back to itself only so many times before it reads a number:
     far more than any description goes through, so it is refused as one that
     is only itself, while a reader that went round for ever reads the number
     and fails here rather than hanging the suite. *)
  let times = 100_000 in
  let rec bare n = if n = 0 then J.int else J.rec' (lazy (bare (n - 1))) in
  read "itself alone is read as nothing" (bare times) "1"
    (Error
       "1:1: the document: This is described only as itself, which reads \
        nothing. (malformed)");
  write "nor written" (bare times) 1
    (Error
       "the value: This is described only as itself, which writes nothing. \
        (unspellable)");
  let rec mapped n =
    if n = 0 then J.int
    else J.map ~parse:Fun.id ~print:Fun.id (J.rec' (lazy (mapped (n - 1))))
  in
  read "through a map" (mapped times) "1"
    (Error
       "1:1: the document: This is described only as itself, which reads \
        nothing. (malformed)");
  write "through a map, written" (mapped times) 1
    (Error
       "the value: This is described only as itself, which writes nothing. \
        (unspellable)");
  let rec sorts n =
    if n = 0 then J.int
    else
      let next = lazy (sorts (n - 1)) in
      J.any ~dec_number:(J.rec' next)
        ~dec_array:(J.map ~parse:List.length (J.list (J.rec' next)))
        ~enc:(fun _ -> J.rec' next)
        ()
  in
  read "inside what it reads" (sorts times) "[1]"
    (Error
       "1:2: [0]: This is described only as itself, which reads nothing. \
        (malformed)");
  write "through a value of several sorts" (sorts times) 1
    (Error
       "the value: This is described only as itself, which writes nothing. \
        (unspellable)");
  (* Reached only once the bounded ones above are refused. *)
  let rec cycle = lazy (J.rec' cycle) in
  read "one that comes back to itself for ever" (J.rec' cycle) "1"
    (Error
       "1:1: the document: This is described only as itself, which reads \
        nothing. (malformed)");
  write "nor written, for ever" (J.rec' cycle) 1
    (Error
       "the value: This is described only as itself, which writes nothing. \
        (unspellable)");
  let twice = J.rec' (lazy (J.rec' (lazy J.int))) in
  read "two descriptions of themselves, one in the other" twice "1" (Ok 1);
  let chain = Some { next = Some { next = None } } in
  Alcotest.(check (result string string))
    "and an option of the group, derived" (Ok {|{"next":{"next":null}}|})
    (written chain_shape chain);
  Alcotest.(check bool)
    "read back" true
    (J.Json.decode chain_shape {|{"next":{"next":null}}|} = Ok chain)

let malformed_descriptions () =
  let refused (type a) name message (f : unit -> a) =
    Alcotest.check_raises name (Invalid_argument message) (fun () ->
        ignore (f () : a))
  in
  let obj () = J.Object.map (fun a -> a) in
  let case tag =
    J.Object.Case.map tag (J.Object.map () |> J.Object.finish) ~dec:Fun.id
  in
  refused "a multiple of zero"
    "Wiretype.int_bounded: multiple_of is 0, and must be positive" (fun () ->
      J.int_bounded ~multiple_of:0 ());
  refused "a negative multiple"
    "Wiretype.int64_bounded: multiple_of is -5, and must be positive" (fun () ->
      J.int64_bounded ~multiple_of:(-5L) ());
  refused "a multiple that is not a number"
    "Wiretype.number_bounded: multiple_of is nan, and must be positive"
    (fun () -> J.number_bounded ~multiple_of:Float.nan ());
  refused "a bound no number meets"
    "Wiretype.number_bounded: max is -inf, which no number meets" (fun () ->
      J.number_bounded ~max:Float.neg_infinity ());
  refused "nor a number above"
    "Wiretype.number_bounded: above is inf, which no number meets" (fun () ->
      J.number_bounded ~above:Float.infinity ());
  refused "a bound that is no number"
    "Wiretype.number_bounded: min is nan, which no number meets" (fun () ->
      J.number_bounded ~min:Float.nan ());
  refused "an int's bounds that nothing is between"
    "Wiretype.int_bounded: min is 5 and max 3, which no integer meets"
    (fun () -> J.int_bounded ~min:5 ~max:3 ());
  refused "an int64's"
    "Wiretype.int64_bounded: min is 5 and max -5, which no integer meets"
    (fun () -> J.int64_bounded ~min:5L ~max:(-5L) ());
  refused "a number's"
    "Wiretype.number_bounded: min is 2 and max 1, which no number meets"
    (fun () -> J.number_bounded ~min:2. ~max:1. ());
  refused "a number's, one of them exclusive"
    "Wiretype.number_bounded: min is 1 and below 1, which no number meets"
    (fun () -> J.number_bounded ~min:1. ~below:1. ());
  refused "a number's, the other exclusive"
    "Wiretype.number_bounded: above is 1 and max 1, which no number meets"
    (fun () -> J.number_bounded ~above:1. ~max:1. ());
  refused "a number's, both exclusive"
    "Wiretype.number_bounded: above is 0 and below 0, which no number meets"
    (fun () -> J.number_bounded ~above:0. ~below:0. ());
  refused "a length's"
    "Wiretype.string_bounded: min_length is 3 and max_length 2, which no \
     string meets" (fun () -> J.string_bounded ~min_length:3 ~max_length:2 ());
  refused "a negative length"
    "Wiretype.string_bounded: max_length is -1, and a count is never negative"
    (fun () -> J.string_bounded ~max_length:(-1) ());
  refused "a list's count"
    "Wiretype.list: min_items is 2 and max_items 1, which no list meets"
    (fun () -> J.list ~min_items:2 ~max_items:1 J.int);
  refused "a negative count"
    "Wiretype.list: min_items is -1, and a count is never negative" (fun () ->
      J.list ~min_items:(-1) J.int);
  refused "a map's count"
    "Wiretype.dict: min_properties is 2 and max_properties 1, which no map \
     meets" (fun () ->
      J.dict ~min_properties:2 ~max_properties:1 ~key:J.string ~value:J.int ());
  refused "a negative count of members"
    "Wiretype.dict: max_properties is -2, and a count is never negative"
    (fun () -> J.dict ~max_properties:(-2) ~key:J.string ~value:J.int ());
  Alcotest.(check bool)
    "but bounds that one value meets are bounds" true
    (List.for_all Result.is_ok
       [
         J.Json.decode (J.int_bounded ~min:3 ~max:3 ()) "3" |> Result.map ignore;
         J.Json.decode (J.number_bounded ~min:1. ~max:1. ()) "1"
         |> Result.map ignore;
         J.Json.decode (J.string_bounded ~min_length:0 ~max_length:0 ()) {|""|}
         |> Result.map ignore;
         J.Json.decode (J.list ~min_items:1 ~max_items:1 J.int) "[1]"
         |> Result.map ignore;
       ]);
  Alcotest.(check bool)
    "but one every number meets is none" true
    (Result.is_ok
       (J.Json.decode
          (J.number_bounded ~min:Float.neg_infinity ~max:Float.infinity
             ~above:Float.neg_infinity ~below:Float.infinity ())
          "-1e308"));
  refused "two values, one word" "Wiretype.enum: two values are written \"a\""
    (fun () -> J.enum (fun _ -> "a") [ 1; 2 ]);
  refused "a member described twice"
    "Wiretype.Object.finish: the member \"a\" is described twice" (fun () ->
      J.Object.map (fun a _ -> a)
      |> J.Object.mem "a" J.int ~enc:Fun.id
      |> J.Object.opt_mem "a" J.int ~enc:Option.some
      |> J.Object.finish);
  let over what =
    Printf.sprintf
      "Wiretype.Object.opt_mem: the member \"a\" is over %s, which writes null \
       for a value of its own, so Some of it would be written as null and read \
       back as None; describe it with mem ~absent over that description"
      what
  and opt shape () =
    J.Object.map Fun.id
    |> J.Object.opt_mem "a" shape ~enc:Fun.id
    |> J.Object.finish
  in
  let maybe = J.map ~kind:"maybe" ~parse:Fun.id ~print:Fun.id (J.nullable J.int)
  and cell =
    J.any ~kind:"cell" ~dec_null:(J.null 0) ~dec_number:J.int
      ~enc:(fun n -> if n = 0 then J.null 0 else J.int)
      ()
  in
  refused "an optional member over a nullable" (over "integer or null")
    (opt (J.nullable J.int));
  refused "over null" (over "null") (opt (J.null ()));
  refused "over any JSON, whose Null is null" (over "JSON") (opt J.Value.shape);
  refused "over a kind of a nullable" (over "maybe") (opt maybe);
  refused "over a value of several sorts that reads null" (over "cell")
    (opt cell);
  let nested what =
    Printf.sprintf
      "Wiretype.nullable: %s writes null for a value of its own, so None and \
       Some of it would both be written as null; tell them apart with a \
       variant"
      what
  in
  refused "an option of an option" (nested "integer or null") (fun () ->
      J.nullable (J.nullable J.int));
  refused "wherever it is: a list's item" (nested "integer or null") (fun () ->
      J.list (J.nullable (J.nullable J.int)));
  refused "a map's value" (nested "integer or null") (fun () ->
      J.dict ~key:J.string ~value:(J.nullable (J.nullable J.int)) ());
  refused "a member read as a default when absent" (nested "integer or null")
    (fun () ->
      J.Object.map Fun.id
      |> J.Object.mem "a" ~absent:None
           (J.nullable (J.nullable J.int))
           ~enc:Fun.id
      |> J.Object.finish);
  refused "an option of null" (nested "null") (fun () -> J.nullable (J.null ()));
  refused "of any JSON" (nested "JSON") (fun () -> J.nullable J.Value.shape);
  refused "of a kind of a nullable" (nested "maybe") (fun () ->
      J.nullable maybe);
  refused "of a value of several sorts that reads null" (nested "cell")
    (fun () -> J.nullable cell);
  let itself = lazy (J.nullable J.int) in
  refused "of a description of itself that is one" (nested "integer or null")
    (fun () -> J.nullable (J.rec' itself));
  refused "a member that is the union's tag"
    "Wiretype.Object.finish: the member \"t\" is described twice" (fun () ->
      J.Object.map (fun _ c -> c)
      |> J.Object.mem "t" J.int ~enc:(fun _ -> 0)
      |> J.Object.case_mem "t" J.string ~enc:Fun.id
           ~enc_case:(fun () -> J.Object.Case.value (case "a") ())
           [ J.Object.Case.make (case "a") ]
      |> J.Object.finish);
  refused "a member the object and its case both describe"
    "Wiretype.Object.finish: the member \"a\" is described twice: by the \
     object and by its case \"c\"" (fun () ->
      let c =
        J.Object.Case.map "c"
          (obj () |> J.Object.mem "a" J.int ~enc:Fun.id |> J.Object.finish)
          ~dec:Fun.id
      in
      J.Object.map (fun _ c -> c)
      |> J.Object.mem "a" J.int ~enc:Fun.id
      |> J.Object.case_mem "t" J.string ~enc:Fun.id
           ~enc_case:(J.Object.Case.value c)
           [ J.Object.Case.make c ]
      |> J.Object.finish);
  refused "two cases tagged alike"
    "Wiretype.Object.finish: two cases of the union \"t\" are tagged \"a\""
    (fun () ->
      obj ()
      |> J.Object.case_mem "t" J.string ~enc:Fun.id
           ~enc_case:(fun () -> J.Object.Case.value (case "a") ())
           [ J.Object.Case.make (case "a"); J.Object.Case.make (case "a") ]
      |> J.Object.finish);
  refused "two unions"
    "Wiretype.Object.finish: \"t1\" and \"t2\" are each a union's tag, and an \
     object has one union" (fun () ->
      J.Object.map (fun a _ -> a)
      |> J.Object.case_mem "t1" J.string ~enc:Fun.id
           ~enc_case:(fun () -> J.Object.Case.value (case "a") ())
           [ J.Object.Case.make (case "a") ]
      |> J.Object.case_mem "t2" J.string ~enc:Fun.id
           ~enc_case:(fun () -> J.Object.Case.value (case "b") ())
           [ J.Object.Case.make (case "b") ]
      |> J.Object.finish);
  refused "a case with a union of its own"
    "Wiretype.Object.Case.map: a case is an object with no union of its own, \
     since an object has one" (fun () ->
      J.Object.Case.map "outer"
        (obj ()
        |> J.Object.case_mem "inner" J.string ~enc:Fun.id
             ~enc_case:(fun () -> J.Object.Case.value (case "a") ())
             [ J.Object.Case.make (case "a") ]
        |> J.Object.finish)
        ~dec:Fun.id);
  refused "a case that is no object"
    "Wiretype.Object.Case.map: a case is an object, and this one is described \
     as list of integer; describe an object, as a constructor's inline record \
     is" (fun () -> J.Object.Case.map "a" (J.list J.int) ~dec:Fun.id);
  refused "a case that is the union it is a case of"
    "Wiretype.Object.Case.map: a case is an object, and this one is the union \
     it is a case of" (fun () ->
      let rec u =
        lazy
          (obj ()
          |> J.Object.case_mem "t" J.string ~enc:Fun.id
               ~enc_case:(fun () -> J.Object.Case.value (case "a") ())
               [
                 J.Object.Case.make
                   (J.Object.Case.map "b" (J.rec' u) ~dec:Fun.id);
               ]
          |> J.Object.finish)
      in
      Lazy.force u);
  refused "a tag that cannot be written"
    "Wiretype.Object.finish: a tag of the union \"t\": This value is read and \
     never written." (fun () ->
      obj ()
      |> J.Object.case_mem "t"
           (J.map ~parse:Fun.id J.string)
           ~enc:Fun.id
           ~enc_case:(fun () -> J.Object.Case.value (case "a") ())
           [ J.Object.Case.make (case "a") ]
      |> J.Object.finish);
  refused "a member left out that is read as required"
    "Wiretype.Object.finish: the member \"a\" is left out by omit and has no \
     absent to be read as" (fun () ->
      obj () |> J.Object.mem "a" J.int ~omit:(Int.equal 0) |> J.Object.finish);
  refused "a tag left out that is read as required"
    "Wiretype.Object.finish: the member \"t\" is left out by omit and has no \
     absent to be read as" (fun () ->
      obj ()
      |> J.Object.case_mem "t" J.string ~omit:(String.equal "a") ~enc:Fun.id
           ~enc_case:(fun () -> J.Object.Case.value (case "a") ())
           [ J.Object.Case.make (case "a") ]
      |> J.Object.finish);
  refused "a read-only member read with nothing to build it from"
    "Wiretype.Object.finish: the member \"id\" is read-only, so a request's is \
     never read, and it has no absent to be read as; give it one, or describe \
     an object that is only written with enc_only" (fun () ->
      obj ()
      |> J.Object.mem "id" J.int ~access:Read_only ~enc:Fun.id
      |> J.Object.finish);
  Alcotest.(check (result string string))
    "but one that is only written needs none" (Ok {|{"id":1}|})
    (written
       (J.Object.enc_only ()
       |> J.Object.mem "id" J.int ~access:Read_only ~enc:Fun.id
       |> J.Object.finish)
       1);
  Alcotest.(check (result string string))
    "but one that is never read may leave out what it likes" (Ok "{}")
    (written
       (J.Object.enc_only ()
       |> J.Object.mem "a" J.int ~enc:Fun.id ~omit:(Int.equal 0)
       |> J.Object.finish)
       0)

(* ------------------------------------------------------------------ *)
(* The ready-made kinds *)

(* The rows are fixtures/kinds.json, which test/zod/kinds.test.ts reads too:
   each a string, whether the server takes it and whether the browser's Zod
   check does -- [zod], left out where it is the server's answer, and null
   where the browser's runtime decides it, as its IDNA does a bad Punycode
   label. The two answers are equal but where the browser is the looser -- a
   URI the URL standard takes and RFC 3986 does not, an instant past the
   years 0000 to 9999 once in UTC, a duration longer than an [Mtime.Span.t]
   holds -- so the server never takes what the browser refuses. This suite
   checks the server's answer; the browser's is the Zod rows' to check. *)
let kinds =
  lazy
    (let text =
       In_channel.with_open_bin "fixtures/kinds.json" In_channel.input_all
     in
     match J.Json.decode Fixtures.Rows.kind_rows text with
     | Ok kinds -> kinds
     | Error ps -> Alcotest.fail (P.list_to_string ps))

(* A label is decoded in time that grows with the square of its length, so
   one longer than DNS allows, 63 octets, is refused before it is decoded.
   Decoding allocates as it goes, so what reading allocates counts the
   work, the same on any machine: a label twice as long is twice as much. *)
let long_label () =
  let allocated length =
    let uri = "https://xn--" ^ String.make length 'a' ^ ".com/" in
    let text = V.to_string (V.String uri) in
    let before = Gc.allocated_bytes () in
    let read = J.Json.decode J.uri text in
    let after = Gc.allocated_bytes () in
    Alcotest.(check bool) "refused" false (Result.is_ok read);
    after -. before
  in
  let short = allocated 2_000 and long = allocated 4_000 in
  Alcotest.(check bool)
    (Printf.sprintf "at once: %.0f bytes, then %.0f" short long)
    true
    (long < 2.5 *. short)

let kind_rows name shape () =
  match List.assoc_opt name (Lazy.force kinds) with
  | None -> Alcotest.failf "fixtures/kinds.json has no %s" name
  | Some rows ->
      List.iter
        (fun (r : Fixtures.Rows.kind_row) ->
          Alcotest.(check bool)
            (Printf.sprintf "%s %S" name r.text)
            r.server
            (Result.is_ok (J.Json.decode shape (V.to_string (V.String r.text)))))
        rows

let malformed () =
  Alcotest.(check (list problem))
    "a kind's refusal is at its place"
    [ ("", "malformed") ]
    (problems {|"2026-02-30"|} J.date)

(* A kind of the application's own: an order's number, [ord-] and digits. *)
let order_number_of s =
  let n = String.length s in
  let digits = if n > 4 then String.sub s 4 (n - 4) else "" in
  if
    String.starts_with ~prefix:"ord-" s
    && (not (String.equal digits ""))
    && String.for_all (function '0' .. '9' -> true | _ -> false) digits
  then
    Option.to_result ~none:"This order number is too long."
      (int_of_string_opt digits)
  else Error "An order number is ord- and digits."

let order_number =
  J.kind ~kind:"order number" ~parse:order_number_of
    ~print:(Printf.sprintf "ord-%d") J.string

let own_kinds () =
  Alcotest.(check (result int (list problem)))
    "read by its parse" (Ok 42)
    (Result.map_error (fun _ -> []) (J.Json.decode order_number {|"ord-42"|}));
  Alcotest.(check (list problem))
    "its refusal is at its place"
    [ ("[1]", "malformed") ]
    (problems {|["ord-1", "ord-x"]|} (J.list order_number));
  Alcotest.(check (list string))
    "in parse's words"
    [ "An order number is ord- and digits." ]
    (match J.Json.decode order_number {|"7"|} with
    | Ok _ -> []
    | Error ps -> List.map (fun (p : P.t) -> p.message) ps);
  Alcotest.(check (list problem))
    "and what is not even its description's is that description's problem"
    [ ("", "unexpected_type") ]
    (problems "7" order_number);
  Alcotest.(check (result string string))
    "written by its print" (Ok {|"ord-42"|}) (written order_number 42);
  let code = function
    | Ok s -> Ok s
    | Error (e : J.Unwritable.t) -> Error (J.Unwritable.code_to_string e.code)
  in
  Alcotest.(check (result string string))
    "and without print, only read" (Error "read_only")
    (code
       (J.Json.encode
          (J.kind ~kind:"order number" ~parse:order_number_of J.string)
          42));
  Alcotest.(check (list string))
    "named by its name"
    [ "order number"; "list of order number" ]
    [ J.name order_number; J.name (J.list order_number) ]

(* Whatever value a kind can write, it reads back as itself. *)
let round_trip name shape gen ~equal ~print =
  QCheck.Test.make ~count:2000 ~name:(name ^ " reads back what it writes")
    (QCheck.make ~print gen) (fun v ->
      match written shape v with
      | Error m ->
          QCheck.Test.fail_reportf "%s cannot be written: %s" (print v) m
      | Ok s -> (
          match J.Json.decode shape s with
          | Ok w -> equal v w
          | Error ps -> QCheck.Test.fail_report (P.list_to_string ps)))

let kinds_round_trip =
  let open QCheck.Gen in
  let bytes = string_size ~gen:char (int_bound 40) in
  let hex =
    string_size
      ~gen:(oneof_list (List.init 16 (fun i -> "0123456789abcdef".[i])))
      (return 32)
  in
  let uuid (h, version, variant) =
    let part i n = String.sub h i n in
    Printf.sprintf "%s-%s-%c%s-%c%s-%s" (part 0 8) (part 8 4)
      "12345678".[version] (part 13 3) "89ab".[variant] (part 17 3) (part 20 12)
  in
  let date (y, m, d) = Printf.sprintf "%04d-%02d-%02d" y m d in
  let same_date (y, m, d) (y', m', d') = y = y' && m = m' && d = d' in
  (* Every instant Ptime holds, to the picosecond, and every span Mtime
     does, to the nanosecond: each reads back to the millisecond. *)
  let first_day, _ = Ptime.Span.to_d_ps (Ptime.to_span Ptime.min) in
  let last_day, _ = Ptime.Span.to_d_ps (Ptime.to_span Ptime.max) in
  let to_ms span =
    let ms = Int64.unsigned_div (Mtime.Span.to_uint64_ns span) 1_000_000L in
    Mtime.Span.of_uint64_ns (Int64.mul ms 1_000_000L)
  in
  [
    round_trip "an instant, to the millisecond," J.instant
      (map2
         (fun d ps -> Ptime.v (d, ps))
         (int_range first_day last_day)
         (map Int64.of_int (int_range 0 86_399_999_999_999_999)))
      ~equal:(fun v w -> Ptime.equal (Ptime.truncate ~frac_s:3 v) w)
      ~print:(Ptime.to_rfc3339 ~frac_s:12);
    round_trip "a date" J.date
      (triple (int_range 0 9999) (int_range 1 12) (int_range 1 28))
      ~equal:same_date ~print:date;
    round_trip "a duration, to the millisecond," J.duration
      (map Mtime.Span.of_uint64_ns
         (oneof [ int64; map Int64.of_int (int_range 0 100_000_000_000_000) ]))
      ~equal:(fun v w -> Mtime.Span.equal (to_ms v) w)
      ~print:(fun v -> Printf.sprintf "%Luns" (Mtime.Span.to_uint64_ns v));
    round_trip "a uuid" (J.uuid ())
      (map
         (fun parts ->
           Option.value ~default:Uuidm.nil (Uuidm.of_string (uuid parts)))
         (triple hex (int_bound 7) (int_bound 3)))
      ~equal:Uuidm.equal ~print:Uuidm.to_string;
    round_trip "base64" J.base64 bytes ~equal:String.equal
      ~print:(Printf.sprintf "%S");
    round_trip "base64url" J.base64url bytes ~equal:String.equal
      ~print:(Printf.sprintf "%S");
  ]

(* One value has one spelling: what a kind reads it writes back as itself. *)
let spellings () =
  let round shape text expected =
    Alcotest.(check (result string string))
      text (Ok expected)
      (match J.Json.decode shape (V.to_string (V.String text)) with
      | Error _ -> Error "refused"
      | Ok v -> written shape v)
  in
  round J.instant "2026-09-30T12:00:00Z" {|"2026-09-30T12:00:00.000Z"|};
  round J.instant "2026-09-30T17:30:00.123999+05:30"
    {|"2026-09-30T12:00:00.123Z"|};
  round J.instant "1969-12-31T23:59:59.999Z" {|"1969-12-31T23:59:59.999Z"|};
  round J.duration "P1DT1H1M1.001S" {|"P1DT1H1M1.001S"|};
  round J.duration "PT90M" {|"PT1H30M"|};
  round J.duration "P2W" {|"P14D"|};
  round J.duration "PT0S" {|"PT0S"|};
  round J.duration "PT1,5S" {|"PT1.5S"|};
  round (J.uuid ()) "01890A5D-AC96-7A3B-9E5A-5F1C2A7B8C9D"
    {|"01890a5d-ac96-7a3b-9e5a-5f1c2a7b8c9d"|};
  round J.base64 "QR==" {|"QQ=="|};
  Alcotest.(check bool)
    "a uuid is a Uuidm.t" true
    (match
       J.Json.decode (J.uuid ()) {|"01890A5D-AC96-7A3B-9E5A-5F1C2A7B8C9D"|}
     with
    | Ok u ->
        Option.equal Uuidm.equal (Some u)
          (Uuidm.of_string "01890a5d-ac96-7a3b-9e5a-5f1c2a7b8c9d")
    | Error _ -> false);
  let unspellable shape u =
    match J.Json.encode shape u with
    | Error { code = J.Unwritable.Unspellable; _ } -> true
    | Ok _ | Error _ -> false
  in
  Alcotest.(check (list bool))
    "and one written as no UUID it reads is refused"
    [ true; true; false; false ]
    [
      unspellable (J.uuid ~version:V7 ()) (Uuidm.v4 (Bytes.make 16 '\x2a'));
      unspellable (J.uuid ())
        (Option.value ~default:Uuidm.nil
           (Uuidm.of_binary_string (String.make 16 '\x11')));
      unspellable (J.uuid ()) Uuidm.nil;
      unspellable (J.uuid ()) Uuidm.max;
    ];
  Alcotest.(check bool)
    "an instant is a Ptime.t" true
    (match J.Json.decode J.instant {|"1970-01-01T00:00:00Z"|} with
    | Ok t -> Ptime.equal t Ptime.epoch
    | Error _ -> false);
  Alcotest.(check (list (result string string)))
    "written to the millisecond, toward the past"
    [
      Ok {|"0000-01-01T00:00:00.000Z"|};
      Ok {|"9999-12-31T23:59:59.999Z"|};
      Ok {|"1969-12-31T23:59:59.999Z"|};
    ]
    (List.map (written J.instant)
       [ Ptime.min; Ptime.max; Ptime.v (-1, 86_399_999_999_999_999L) ]);
  Alcotest.(check bool)
    "a duration is an Mtime.Span.t" true
    (match J.Json.decode J.duration {|"PT1.5S"|} with
    | Ok d -> Mtime.Span.equal d (Mtime.Span.of_uint64_ns 1_500_000_000L)
    | Error _ -> false);
  Alcotest.(check (list (result string string)))
    "written to the millisecond, the longest span included"
    [ Ok {|"PT0.001S"|}; Ok {|"PT0S"|}; Ok {|"P213503DT23H34M33.709S"|} ]
    (List.map (written J.duration)
       [
         Mtime.Span.of_uint64_ns 1_999_999L;
         Mtime.Span.of_uint64_ns 999_999L;
         Mtime.Span.max_span;
       ]);
  Alcotest.(check (list problem))
    "a negative duration is refused, as is one longer than a span holds"
    [ ("", "malformed"); ("", "malformed") ]
    (problems {|"-PT1S"|} J.duration @ problems {|"P213504D"|} J.duration);
  Alcotest.(check (result string string))
    "a date past the years is not written"
    (Error
       "the value: 10000-1-1 is not a date of the years 0000 to 9999. \
        (unspellable)")
    (written J.date (10000, 1, 1))

(* Whether [s] holds [sub]: what the schema rows look for in a document. *)
let contains s sub =
  let n = String.length s and m = String.length sub in
  let rec at i =
    i + m <= n && (String.equal (String.sub s i m) sub || at (i + 1))
  in
  at 0

(* ------------------------------------------------------------------ *)
(* Derived *)

type placed = {
  row : int; [@min 0] [@max 18]  (** from the top *)
  col : int; [@min 0] [@max 18]
  note : string option; [@max_length 5]
  as_ : string; [@default "black"]
  board_size : int; [@key "size"] [@default 19]
}
[@@deriving wiretype]
(** A stone placed. *)

(* A field renamed on the wire keeps its OCaml name for a printer of OCaml,
   a keyword's as much as one [@key] names; one the wire spells as it is
   gives none. *)
let derived_fields_keep_their_names () =
  let ctx = J.Schema.create () in
  ignore
    (J.Schema.walk ctx J.Schema.Encode ~at:"placed" placed_shape : J.Schema.t);
  let rec object_of = function
    | J.Schema.Object o -> Some o
    | J.Schema.Described { schema; _ } -> object_of schema
    | _ -> None
  in
  match List.find_map (fun (_, s) -> object_of s) (J.Schema.components ctx) with
  | Some o ->
      Alcotest.(check (list (pair string (option string))))
        "each member's field"
        [
          ("row", None);
          ("col", None);
          ("note", None);
          ("as", Some "as_");
          ("size", Some "board_size");
        ]
        (List.map (fun (p : J.Schema.prop) -> (p.name, p.field)) o.props)
  | None -> Alcotest.fail "placed is an object"

type side = Black_side | White_side | Not_a_side [@@deriving wiretype]

(** Which way it faces. *)
type facing = North | South [@@deriving wiretype]

(** A turn taken. *)
type steer = Left of { degrees : int } | Back [@@deriving wiretype]

type order =
  | Find of { rank : int; minutes : int option }
  | Cancel of { id : string }
  | Wait
[@@deriving wiretype]

type shape = [ `Dot | `Point of placed ] [@@tag "kind"] [@@deriving wiretype]

type tree = { label : string; children : tree list [@default []] }
[@@deriving wiretype]

(* A union whose case holds another of itself, as a recursive variant in a
   request does: a [Neg] around a [Neg] around a [Lit]. *)
type negated = Neg of { x : negated } | Lit of { pad : string }
[@@deriving wiretype]

(* A recursive type with a parameter, whose description is a new one at
   every level, each built where a document first reaches it. *)
type 'a grove = Leaf | Node of { value : 'a; kids : 'a grove list }
[@@deriving wiretype]

type 'a boxed = { inside : 'a; count : int }
[@@rename_all camel] [@@deriving wiretype]

type 'a labelled = { label : string; held : 'a }
[@@kind "labelled"] [@@deriving wiretype]

(* A union of expressions, each through the other: a group with no
   parameters whose types refer to each other. *)
type expr = Num of { n : int } | Add of operands
and operands = { l : expr; r : expr } [@@deriving wiretype]

(* What the attributes a derived record may carry write. *)
type hue = Red | Dark_blue
[@@rename_all kebab] [@@kind "hue"] [@@deriving wiretype]

type login = {
  user : string;
  password : string; [@write_only]
  id : int64; [@min 1L] [@max 10L]
  shout : string;
      [@with J.map ~parse:String.uppercase_ascii ~print:Fun.id J.string]
  tags : (string[@with J.string_bounded ~max_length:3 ()]) list;
}
[@@deriving wiretype]

(* A declared polymorphic variant described by hand, as any type can be. *)
type switch =
  ([ `On | `Off ]
  [@with
    J.map
      ~parse:(fun b -> if b then `On else `Off)
      ~print:(function `On -> true | `Off -> false)
      J.bool])
[@@deriving wiretype]

let derived_attributes () =
  Alcotest.(check (result string string))
    "a polymorphic variant's [@with] is what is written" (Ok "[true,false]")
    (written (J.list switch_shape) [ `On; `Off ]);
  Alcotest.(check (result string string))
    "a group of two, each through the other"
    (Ok {|{"type":"add","l":{"type":"num","n":1},"r":{"type":"num","n":2}}|})
    (written expr_shape (Add { l = Num { n = 1 }; r = Num { n = 2 } }));
  Alcotest.(check (result string string))
    "kebab words" (Ok {|["red","dark-blue"]|})
    (written (J.list hue_shape) [ Red; Dark_blue ]);
  Alcotest.(check string) "named by [@@kind]" "hue" (J.name hue_shape);
  Alcotest.(check (list problem))
    "an int64's bounds, and an item's [@with]"
    [ ("id", "too_large"); ("tags[0]", "too_long") ]
    (problems
       {|{"user":"a","password":"p","id":11,"shout":"x","tags":["long"]}|}
       login_shape);
  match
    J.Json.decode login_shape
      {|{"user":"a","password":"p","id":2,"shout":"hey","tags":[]}|}
  with
  | Error ps -> Alcotest.failf "a login: %s" (P.list_to_string ps)
  | Ok l ->
      Alcotest.(check string) "a field's [@with]" "HEY" l.shout;
      let ctx = J.Schema.create () in
      let root = J.Schema.walk ctx J.Schema.Encode ~at:"login" login_shape in
      Alcotest.(check bool)
        "a write-only member is in no answer" false
        (contains
           (J.Value.to_string
              (J.Schema.Json_schema.document (J.Schema.components ctx) root))
           "password")

(* What a person might have in scope, and types the deriver once wrote code
   for that did not compile: a pipe of the caller's own, a group mixing a
   type with a parameter and one without, a parameter beside a type whose
   name its argument took, and exclusive bounds. *)
module Awkward = struct
  let ( |> ) x _ = x

  type 'a pair = { left : 'a; right : 'a }
  and grid = { cells : int pair list } [@@deriving wiretype]

  type a = { s : string } [@@deriving wiretype]
  type 'a holder = { fixed : a; free : 'a } [@@deriving wiretype]
  type ratio = { r : float [@above 0.] [@below 1.] } [@@deriving wiretype]
end

(* One record by the compiler's names for its types and by the stdlib's
   modules', which describe it alike. *)
module Short = struct
  type t = {
    i : int; [@min 1]
    l : int64;
    f : float;
    s : string;
    b : bool;
    u : unit;
    xs : string list;
    a : float array;
    o : int option;
    d : (string * int) list; [@dict]
  }
  [@@kind "row"] [@@deriving wiretype]
end

module Qualified = struct
  type t = {
    i : Int.t; [@min 1]
    l : Stdlib.Int64.t;
    f : Float.t;
    s : Stdlib.String.t;
    b : Bool.t;
    u : Stdlib.Unit.t;
    xs : String.t List.t;
    a : Float.t Stdlib.Array.t;
    o : Int.t Option.t;
    d : (Stdlib.String.t * Int.t) Stdlib.List.t; [@dict]
  }
  [@@kind "row"] [@@deriving wiretype]
end

let derived_qualified () =
  let schema json =
    let ctx = J.Schema.create () in
    let root = J.Schema.walk ctx J.Schema.Encode ~at:"row" json in
    let components = J.Schema.components ctx in
    ( J.Value.to_string (J.Schema.Json_schema.document components root),
      J.Schema.Zod.components components )
  in
  Alcotest.(check (pair string string))
    "the same schema" (schema Short.shape) (schema Qualified.shape)

(* A time is a [Ptime.t] or an [Mtime.Span.t] and a UUID a [Uuidm.t], and
   the deriver describes each by its kind. *)
type booking = {
  id : Uuidm.t;
  starts : Ptime.t;
  lasts : Mtime.Span.t;
  grace : Mtime.span option;
}
[@@deriving wiretype]

let derived_times () =
  let text =
    {|{"id":"01890a5d-ac96-7a3b-9e5a-5f1c2a7b8c9d","starts":"2026-09-30T12:00:00.000Z","lasts":"PT1H30M","grace":"PT5M"}|}
  in
  Alcotest.(check (result string string))
    "a UUID, an instant and durations, read and written back" (Ok text)
    (match J.Json.decode booking_shape text with
    | Ok b -> written booking_shape b
    | Error ps -> Error (P.list_to_string ps))

let derived_awkward () =
  Alcotest.(check int)
    "the pipe in scope is the caller's" 1 (Awkward.( |> ) 1 2);
  Alcotest.(check (result string string))
    "a group mixing parameters" (Ok {|{"cells":[{"left":1,"right":2}]}|})
    (written Awkward.grid_shape { cells = [ { left = 1; right = 2 } ] });
  Alcotest.(check (result string string))
    "a parameter beside a type of its name"
    (Ok {|{"fixed":{"s":"x"},"free":3}|})
    (written (Awkward.holder_shape J.int) { fixed = { s = "x" }; free = 3 });
  Alcotest.(check (list problem))
    "exclusive bounds"
    [ ("r", "too_large") ]
    (problems {|{"r":1}|} Awkward.ratio_shape)

let derived () =
  let ok shape text =
    Result.map_error (List.map P.to_string) (J.Json.decode shape text)
  in
  let enc shape v = written shape v in
  Alcotest.(check (result string (list string)))
    "a record, its defaults, key and keyword"
    (Ok {|{"row":3,"col":4,"as":"black","size":19}|})
    (Result.bind (ok placed_shape {|{"row":3,"col":4}|}) (fun v ->
         Result.map_error (fun e -> [ e ]) (enc placed_shape v)));
  Alcotest.(check (list problem))
    "its bounds"
    [ ("row", "too_large"); ("note", "too_long") ]
    (problems {|{"row":19,"col":0,"note":"longer"}|} placed_shape);
  Alcotest.(check (result string string))
    "an enum's words" (Ok {|["black_side","not_a_side"]|})
    (enc (J.list side_shape) [ Black_side; Not_a_side ]);
  Alcotest.(check (result string string))
    "a union by its tag" (Ok {|[{"type":"find","rank":3},{"type":"wait"}]|})
    (enc (J.list order_shape) [ Find { rank = 3; minutes = None }; Wait ]);
  (match ok order_shape {|{"id":"x","type":"cancel"}|} with
  | Ok (Cancel { id }) -> Alcotest.(check string) "a case read, tag last" "x" id
  | Ok _ | Error _ -> Alcotest.fail "a cancel");
  Alcotest.(check (result string string))
    "a polymorphic variant, its tag named" (Ok {|{"kind":"dot"}|})
    (enc shape_shape `Dot);
  (match
     ok tree_shape
       {|{"label":"a","children":[{"label":"b","children":[{"label":"c"}]}]}|}
   with
  | Ok t ->
      Alcotest.(check int) "a type that holds itself" 1 (List.length t.children)
  | Error ps -> Alcotest.failf "a tree: %s" (String.concat "; " ps));
  Alcotest.(check (result string string))
    "a parameter, and camelCase" (Ok {|{"inside":true,"count":2}|})
    (enc (boxed_shape J.bool) { inside = true; count = 2 })

(* A recursive type's description is built as its module loads: one first
   built on a request is built by every domain reading it at once, and all
   but one were told [Lazy.Undefined]. *)
let derived_built () =
  let built : type a. a J.t -> bool = function
    | J.Shape.Rec l -> Lazy.is_val l
    | _ -> false
  in
  Alcotest.(check (list bool))
    "a type that holds itself, and a group of two" [ true; true; true ]
    [ built tree_shape; built expr_shape; built operands_shape ]

(* How many of four domains' [read]s raised, each round all four released
   at once on a description [make] makes fresh, so its every description of
   itself is still to be built. A race shows only where the domains meet,
   so the rounds are many; none can raise once each waits. *)
let raised_across_domains make read =
  let raised = Atomic.make 0 in
  for _ = 1 to 300 do
    let shape = make () in
    let go = Atomic.make false in
    let readers =
      List.init 4 (fun _ ->
          Domain.spawn (fun () ->
              while not (Atomic.get go) do
                Domain.cpu_relax ()
              done;
              (match read shape with
              | () -> ()
              | exception _ -> Atomic.incr raised)
              [@litany.allow
                "suspicious-catch-all-handler: the count is of every exception \
                 a read raises, whichever it is"]))
    in
    Atomic.set go true;
    List.iter Domain.join readers
  done;
  Atomic.get raised

(* A description of itself is built by the domain that first reaches it,
   and another reaching it then waits: four domains reading one derived
   ['a grove] at once were told [Lazy.Undefined] at every level none had
   reached yet. *)
let derived_shared () =
  let deep =
    let rec go n =
      if n = 0 then {|{"type":"leaf"}|}
      else Printf.sprintf {|{"type":"node","value":1,"kids":[%s]}|} (go (n - 1))
    in
    go 40
  in
  Alcotest.(check int)
    "no reader raised" 0
    (raised_across_domains
       (fun () -> grove_shape J.int)
       (fun grove -> ignore (J.Json.decode grove deep : (_, _) result)))

(* And one written by hand, whichever way it is reached: read, written,
   walked for a schema, named. *)
let itself_shared () =
  let bush () =
    let bush_of l : bush = Node l
    and of_bush : bush -> _ = function Node l -> l | Leaf -> [] in
    let rec bush =
      lazy
        (let array =
           J.map ~parse:bush_of ~print:of_bush
             (J.list (J.nullable (J.rec' bush)))
         in
         J.any
           ~dec_null:(J.null (Leaf : bush))
           ~dec_array:array
           ~enc:(function
             | (Leaf : bush) -> J.null (Leaf : bush) | Node _ -> array)
           ())
    in
    J.rec' bush
  in
  let rec text n = if n = 0 then "[]" else "[" ^ text (n - 1) ^ "]" in
  let rec value n : bush =
    if n = 0 then Node [] else Node [ Some (value (n - 1)) ]
  in
  List.iter
    (fun (name, use) ->
      Alcotest.(check int) name 0 (raised_across_domains bush use))
    [
      ("read", fun b -> ignore (J.Json.decode b (text 40) : (_, _) result));
      ("written", fun b -> ignore (J.Json.encode b (value 40) : (_, _) result));
      ( "walked",
        fun b ->
          ignore
            (J.Schema.walk (J.Schema.create ()) J.Schema.Decode ~at:"bush" b
              : J.Schema.t) );
      ("named", fun b -> ignore (J.name b : string));
    ]

(* A union went through every member of the unions inside it to find its
   tag, and each of them again, so a document d unions deep was gone
   through d times: a megabyte under 500 took a second. A member's name is
   allocated as it is gone through, so what reading allocates counts how
   often each object was, the same on any machine: twice as deep is twice
   as much, the tag before what it decides or after it. *)
let nested_unions () =
  let nested ~tag_first depth =
    let opening, closing =
      if tag_first then ({|{"type":"neg","x":|}, "}")
      else ({|{"x":|}, {|,"type":"neg"}|})
    in
    String.concat "" (List.init depth (fun _ -> opening))
    ^ {|{"pad":"p","type":"lit"}|}
    ^ String.concat "" (List.init depth (fun _ -> closing))
  in
  let allocated text =
    let before = Gc.allocated_bytes () in
    (match J.Json.decode negated_shape text with
    | Ok _ -> ()
    | Error ps -> Alcotest.fail (P.list_to_string ps));
    Gc.allocated_bytes () -. before
  in
  List.iter
    (fun tag_first ->
      let shallow = allocated (nested ~tag_first 200)
      and deep = allocated (nested ~tag_first 400) in
      Alcotest.(check bool)
        (Printf.sprintf "the tag %s: %.0f bytes, then %.0f"
           (if tag_first then "first" else "last")
           shallow deep)
        true
        (deep < 2.5 *. shallow))
    [ true; false ]

(* What a derived record says of itself reaches a schema: its doc comments
   and its bounds, and an enum's exact words. *)
let derived_schema () =
  let ctx = J.Schema.create () in
  let root = J.Schema.walk ctx J.Schema.Encode ~at:"placed" placed_shape in
  let doc =
    J.Value.to_string
      (J.Schema.Json_schema.document (J.Schema.components ctx) root)
  in
  let has what = Alcotest.(check bool) what true (contains doc what) in
  has {|"description":"A stone placed."|};
  has {|"description":"from the top"|};
  has {|"minimum":0,"maximum":18|};
  has {|"maxLength":5|};
  let zod = J.Schema.Zod.components (J.Schema.components ctx) in
  Alcotest.(check bool)
    "zod bounds" true
    (contains zod "z.int().check(z.gte(0), z.lte(18))");
  let ctx = J.Schema.create () in
  let side = J.Schema.walk ctx J.Schema.Encode ~at:"side" side_shape in
  Alcotest.(check string)
    "an enum's words" {|z.enum(["black_side", "white_side", "not_a_side"])|}
    (J.Schema.Zod.of_t side);
  let ctx = J.Schema.create () in
  let facing = J.Schema.walk ctx J.Schema.Encode ~at:"facing" facing_shape in
  Alcotest.(check string)
    "an enum's doc comment"
    {|{"type":"string","enum":["north","south"],"description":"Which way it faces."}|}
    (V.to_string (J.Schema.Json_schema.of_t facing));
  let ctx = J.Schema.create () in
  let walk at d =
    ignore (J.Schema.walk ctx J.Schema.Encode ~at d : J.Schema.t)
  in
  walk "ints" (boxed_shape J.int);
  walk "texts" (boxed_shape J.string);
  Alcotest.(check (list string))
    "a parameterised type, twice with two arguments, in each place it is" []
    (List.map J.Schema.error_to_string (J.Schema.errors ctx)
    @ List.map fst (J.Schema.components ctx));
  Alcotest.(check string)
    "and named only by [@@kind]" "labelled"
    (J.name (labelled_shape J.int));
  let ctx = J.Schema.create () in
  let steer = J.Schema.walk ctx J.Schema.Encode ~at:"steer" steer_shape in
  Alcotest.(check bool)
    "a union's" true
    (contains
       (V.to_string
          (J.Schema.Json_schema.document (J.Schema.components ctx) steer))
       {|"description":"A turn taken."|})

(* An option is described as any member is: read-only, with examples. Any
   JSON is described by [Value.shape], through whatever alias names it, and an
   array whatever [Array] is in scope. *)
module Profile = struct
  module Array = struct
    let of_list (_ : int list) = "not Stdlib's"
  end

  type t = {
    nick : string option; [@read_only] [@examples [ "ann" ]]
    extra : J.Value.t;
    scores : int array;
  }
  [@@deriving wiretype]
end

(* OCaml's own deprecation is OCaml's: a field carrying it is derived as any
   other, and what is derived trips no alert, which the warnings this is
   built with would make an error. *)
module Renamed = struct
  type t = {
    old : int; [@deprecated "use fresh"]
    older : int; [@ocaml.deprecated]
    fresh : int;
  }
  [@@deriving wiretype]

  type moved = Moved of { was : int } | Gone [@deprecated]
  [@@deriving wiretype]

  type tone = Loud | Quiet [@deprecated] [@@deriving wiretype]
end

let derived_deprecated () =
  Alcotest.(check (result int string))
    "read" (Ok 3)
    (Result.map
       (fun (r : Renamed.t) -> r.fresh)
       (Result.map_error P.list_to_string
          (J.Json.decode Renamed.shape {|{"old":1,"older":2,"fresh":3}|})));
  let ctx = J.Schema.create () in
  let root = J.Schema.walk ctx J.Schema.Encode ~at:"renamed" Renamed.shape in
  Alcotest.(check bool)
    "and no document's" false
    (contains
       (V.to_string
          (J.Schema.Json_schema.document (J.Schema.components ctx) root))
       "deprecated")

(* A read-only member is the server's to give and a write-only one the
   client's: the first is never read, though a client sends back what it
   was given, and the second never written. *)
type account = {
  name : string;
  id : int; [@read_only] [@default 0]
  password : string; [@write_only]
}
[@@deriving wiretype]

let access () =
  Alcotest.(check (result string string))
    "a write-only member is never written" (Ok {|{"name":"a","id":1}|})
    (written account_shape { name = "a"; id = 1; password = "secret" });
  let read shape text =
    Result.map
      (fun a -> (a.id, a.password))
      (Result.map_error P.list_to_string (J.Json.decode shape text))
  in
  Alcotest.(check (result (pair int string) string))
    "a read-only member sent is ignored, and read as its absent"
    (Ok (0, "p"))
    (read account_shape {|{"name":"a","id":5,"password":"p"}|});
  Alcotest.(check (result (pair int string) string))
    "a request as its schema describes it"
    (Ok (0, "p"))
    (read account_shape {|{"name":"a","password":"p"}|});
  let strict =
    J.Object.map (fun name id password -> { name; id; password })
    |> J.Object.mem "name" J.string ~enc:(fun a -> a.name)
    |> J.Object.mem "id" J.int ~access:Read_only ~absent:0 ~enc:(fun a -> a.id)
    |> J.Object.mem "password" J.string ~access:Write_only ~enc:(fun a ->
        a.password)
    |> J.Object.error_unknown |> J.Object.finish
  in
  Alcotest.(check (result (pair int string) string))
    "ignored where a member it does not describe is refused"
    (Ok (0, "p"))
    (read strict {|{"name":"a","id":5,"password":"p"}|});
  Alcotest.(check (list problem))
    "and still one member, given once"
    [ ("id", "repeated_member") ]
    (problems {|{"name":"a","id":1,"id":2,"password":"p"}|} account_shape);
  let schema dir =
    let ctx = J.Schema.create () in
    let root = J.Schema.walk ctx dir ~at:"account" account_shape in
    V.to_string (J.Schema.Json_schema.document (J.Schema.components ctx) root)
  in
  Alcotest.(check (pair bool bool))
    "a request's schema has the write-only member and not the read-only one"
    (true, false)
    ( contains (schema J.Schema.Decode) {|"password"|},
      contains (schema J.Schema.Decode) {|"id"|} );
  Alcotest.(check (pair bool bool))
    "and an answer's the other way round" (false, true)
    ( contains (schema J.Schema.Encode) {|"password"|},
      contains (schema J.Schema.Encode) {|"id"|} )

let derived_options () =
  Alcotest.(check string)
    "the array description is derived where Array is not Stdlib's"
    "not Stdlib's" (Profile.Array.of_list []);
  let walk dir =
    let ctx = J.Schema.create () in
    let root = J.Schema.walk ctx dir ~at:"profile" Profile.shape in
    J.Value.to_string
      (J.Schema.Json_schema.document (J.Schema.components ctx) root)
  in
  Alcotest.(check bool)
    "an answer has it, with its example" true
    (contains (walk J.Schema.Encode) {|"examples":["ann"]|});
  Alcotest.(check bool)
    "a request has it not" false
    (contains (walk J.Schema.Decode) {|"nick"|});
  Alcotest.(check (result string reject))
    "any JSON and an array, read and written, and a read-only option ignored"
    (Ok {|{"extra":{"a":[1]},"scores":[1,2]}|})
    (Result.bind
       (Result.map_error P.list_to_string
          (J.Json.decode Profile.shape
             {|{"nick":"ann","extra":{"a":[1]},"scores":[1,2]}|}))
       (written Profile.shape))

(* Any text a document may hold: code points from all of Unicode but the
   surrogates, as UTF-8. *)
let unicode n =
  QCheck.Gen.(
    map
      (fun cps ->
        let b = Buffer.create 16 in
        List.iter (fun c -> Buffer.add_utf_8_uchar b (Uchar.of_int c)) cps;
        Buffer.contents b)
      (list_size (int_bound n)
         (oneof
            [
              int_range 0 0x7F; int_range 0x80 0xD7FF; int_range 0xE000 0x10FFFF;
            ])))

(* A union built directly, whose first case's tag JSON cannot write: no
   JSON document has it, so none is read as that case, null least of all,
   and a value of that case is not written; TOML writes it, and reads it. *)
type tagged = A | B

let unwritable_tag () =
  let module S = J.Shape in
  let case tag v : (tagged, tagged, float) S.case_map =
    {
      tag;
      case_about = { kind = ""; doc = "" };
      obj = { unknown = S.Skip; fields = S.Build v };
      build = Some Fun.id;
    }
  in
  let a = case Float.nan A and b = case 1. B in
  let shape : tagged J.t =
    S.Object
      ( { kind = ""; doc = "" },
        {
          unknown = S.Skip;
          fields =
            S.Cases
              ( S.Build Fun.id,
                S.Tagged
                  {
                    name = "type";
                    doc = "";
                    shape = J.number;
                    absent = None;
                    omit = None;
                    enc = Some Fun.id;
                    enc_case =
                      (function
                      | A -> S.Case_value (a, A)
                      | B -> S.Case_value (b, B));
                    cases = [ S.Case a; S.Case b ];
                  } );
        } )
  in
  let read decode text =
    match decode shape text with
    | Ok A -> "A"
    | Ok B -> "B"
    | Error [ p ] when String.equal text "type = 2.0\n" -> P.to_string p
    | Error ps ->
        String.concat "; "
          (List.map P.code_to_string (List.map (fun (p : P.t) -> p.code) ps))
  in
  Alcotest.(check (list string))
    "null is no case's tag, and nan is one where it is written"
    [
      "unknown_word";
      "A";
      "B";
      "B";
      "1:8: type: This must be one of nan or 1. (unknown_word)";
    ]
    [
      read J.Json.decode {|{"type": null}|};
      read J.Toml.decode "type = nan\n";
      read J.Json.decode {|{"type": 1}|};
      read J.Toml.decode "type = 1.0\n";
      read J.Toml.decode "type = 2.0\n";
    ];
  Alcotest.(check (list string))
    "and a value of that case written where it is"
    [ "type unspellable"; "type = nan\n" ]
    (List.map
       (fun r ->
         match r with
         | Ok s -> s
         | Error (e : J.Unwritable.t) ->
             P.path e.at ^ " " ^ J.Unwritable.code_to_string e.code)
       [ J.Json.encode shape A; J.Toml.encode shape A ]);
  let on_day =
    J.Object.Case.map (2026, 12, 7)
      (J.Object.map () |> J.Object.finish)
      ~dec:Fun.id
  in
  let dated =
    J.Object.map Fun.id
    |> J.Object.case_mem "on" J.date ~enc:Fun.id
         ~enc_case:(fun () -> J.Object.Case.value on_day ())
         [ J.Object.Case.make on_day ]
    |> J.Object.finish
  in
  Alcotest.(check (result unit string))
    "a date's tag read back in TOML, where it is written as a date" (Ok ())
    (match J.Toml.encode dated () with
    | Error u -> Error (J.Unwritable.to_string u)
    | Ok text -> Result.map_error P.list_to_string (J.Toml.decode dated text))

(* What cannot be written is said at its place, with its code: what [encode]
   writes, [decode] reads. *)
let unwritable () =
  let refused name shape v expected =
    Alcotest.(check (result string string))
      name (Error expected)
      (Result.map_error
         (fun (e : J.Unwritable.t) ->
           P.path e.at ^ " " ^ J.Unwritable.code_to_string e.code)
         (J.Json.encode shape v))
  in
  refused "text that is not UTF-8" J.string "\xff" " not_utf8";
  refused "at its member" move
    { x = 0; y = 0; note = Some "a\xc3"; tags = [] }
    "note not_utf8";
  refused "a member given twice in any JSON" J.Value.shape
    (V.Object [ ("a", V.Array [ V.Object [ ("b", V.Null); ("b", V.Null) ] ]) ])
    "a[0].b repeated_member";
  refused "a map's name written twice"
    (J.dict ~key:J.string ~value:J.int ())
    [ ("a", 1); ("a", 2) ]
    "[1] repeated_member";
  refused "a map's name that is no text"
    (J.dict ~key:J.int ~value:J.int ())
    [ (1, 1) ]
    "[0] name_not_text";
  refused "a description made only to read"
    (J.list (J.map ~parse:Fun.id J.int))
    [ 1 ] "[0] read_only";
  refused "a number that is no JSON number" J.number Float.nan " unspellable";
  refused "nor an infinite one" (J.list J.number) [ Float.infinity ]
    "[0] unspellable";
  refused "nor one in any JSON" J.Value.shape
    (V.Object [ ("a", V.Array [ V.Number Float.neg_infinity ]) ])
    "a[0] unspellable";
  refused "nor any JSON that is one" J.Value.shape (V.Number Float.nan)
    " unspellable";
  refused "a value an enum has no word for"
    (J.enum string_of_int [ 1; 2 ])
    3 " unspellable";
  let case tag =
    J.Object.Case.map tag (J.Object.map () |> J.Object.finish) ~dec:Fun.id
  in
  refused "a case the union does not have"
    (J.Object.map Fun.id
    |> J.Object.case_mem "t" J.string ~enc:Fun.id
         ~enc_case:(fun () -> J.Object.Case.value (case "b") ())
         [ J.Object.Case.make (case "a") ]
    |> J.Object.finish)
    () "t unspellable";
  (* Two cases over one object, which only their tags tell apart. *)
  let point = J.Object.map Fun.id |> J.Object.mem "x" J.int ~enc:Fun.id in
  let point = J.Object.finish point in
  let listed = J.Object.Case.map "x" point ~dec:Fun.id
  and stray = J.Object.Case.map "zzz" point ~dec:Fun.id in
  let union case =
    J.Object.map Fun.id
    |> J.Object.case_mem "type" J.string ~enc:Fun.id
         ~enc_case:(fun n -> J.Object.Case.value case n)
         [ J.Object.Case.make listed ]
    |> J.Object.finish
  in
  refused "and one over the object of a case it has" (union stray) 3
    "type unspellable";
  Alcotest.(check (result string string))
    "and so in TOML" (Error "type unspellable")
    (Result.map_error
       (fun (e : J.Unwritable.t) ->
         P.path e.at ^ " " ^ J.Unwritable.code_to_string e.code)
       (J.Toml.encode (union stray) 3));
  Alcotest.(check (result string string))
    "the case it has, over that object, written" (Ok {|{"type":"x","x":3}|})
    (Result.map_error J.Unwritable.to_string (J.Json.encode (union listed) 3));
  let rec deep n = if n = 0 then V.Null else V.Array [ deep (n - 1) ] in
  Alcotest.(check (result unit string))
    "nested as deep as a reader reads" (Ok ())
    (Result.map (fun _ -> ()) (written J.Value.shape (deep 512)));
  let said v =
    Result.map ignore
      (Result.map_error J.Unwritable.to_string (J.Json.encode J.Value.shape v))
  in
  let first n = String.concat "" (List.init n (fun _ -> "[0]")) in
  (* A log keeps the place a value went deep, never the whole way down. *)
  Alcotest.(check (result unit string))
    "and no deeper, said where it starts"
    (Error
       (first 16
      ^ ": This is nested more than 512 deep, 496 levels below here. (too_deep)"
       ))
    (said (deep 513));
  Alcotest.(check (result unit string))
    "a path from the root"
    (Error
       ("a" ^ first 15
      ^ ": This is nested more than 512 deep, 496 levels below here. (too_deep)"
       ))
    (said (V.Object [ ("a", deep 512) ]));
  Alcotest.(check (result unit (list string)))
    "as a reader says it"
    (Result.map_error (fun e -> [ e ]) (said (deep 513)))
    (Result.map ignore
       (Result.map_error
          (List.map (fun (p : P.t) -> P.to_string { p with place = None }))
          (J.Json.decode J.Value.shape
             (String.make 513 '[' ^ String.make 513 ']'))))

(* What [encode] writes, [decode] reads: a value outside a bound its
   description states is refused on writing, at its place, in the words a
   reader says it in. *)
let out_of_bounds () =
  let refused name shape v expected =
    Alcotest.(check (result unit string))
      name (Error expected)
      (Result.map ignore (written shape v))
  in
  refused "an int above its most"
    (J.list (J.int_bounded ~max:99 ()))
    [ 1; 120 ] "[1]: This must be at most 99. (out_of_bounds)";
  refused "below its least" (J.int_bounded ~min:1 ()) 0
    "the value: This must be at least 1. (out_of_bounds)";
  refused "not its multiple"
    (J.int_bounded ~multiple_of:5 ())
    7 "the value: This must be a multiple of 5. (out_of_bounds)";
  refused "an int64's"
    (J.int64_bounded ~max:10L ())
    11L "the value: This must be at most 10. (out_of_bounds)";
  refused "a number at an exclusive least"
    (J.number_bounded ~above:0. ())
    0. "the value: This must be greater than 0. (out_of_bounds)";
  refused "and most"
    (J.number_bounded ~below:1. ())
    1.5 "the value: This must be less than 1. (out_of_bounds)";
  refused "a number not its multiple"
    (J.number_bounded ~multiple_of:0.01 ())
    0.005 "the value: This must be a multiple of 0.01. (out_of_bounds)";
  refused "text too long"
    (J.string_bounded ~max_length:3 ())
    "abcd" "the value: This must be at most 3 characters long. (out_of_bounds)";
  refused "counted in code points"
    (J.string_bounded ~min_length:2 ())
    "\xc3\xa9"
    "the value: This must be at least 2 characters long. (out_of_bounds)";
  refused "a list of too many"
    (J.list ~max_items:1 J.int)
    [ 1; 2 ] "the value: This must have at most 1 item. (out_of_bounds)";
  refused "a map of too few"
    (J.dict ~min_properties:1 ~key:J.string ~value:J.int ())
    [] "the value: This must have at least 1 member. (out_of_bounds)";
  refused "a map's name"
    (J.dict ~key:(J.string_bounded ~max_length:1 ()) ~value:J.int ())
    [ ("ab", 1) ]
    "[0]: This must be at most 1 character long. (out_of_bounds)";
  refused "a derived member" placed_shape
    { row = 19; col = 0; note = None; as_ = "black"; board_size = 19 }
    "row: This must be at most 18. (out_of_bounds)";
  Alcotest.(check (result string string))
    "and one within them written" (Ok "19.99")
    (written (J.number_bounded ~multiple_of:0.01 ()) 19.99)

type bounded = {
  small : int; [@min -3] [@max 3] [@multiple_of 2]
  big : int64; [@min 0L]
  ratio : float; [@above 0.] [@below 1.] [@multiple_of 0.125]
  word : string; [@min_length 1] [@max_length 2]
  few : int list; [@max_items 2]
  some : (string * int) list; [@dict] [@min_properties 1]
}
[@@deriving wiretype]

let bounds_round_trip =
  let open QCheck.Gen in
  let bounded =
    map
      (fun ((small, big, ratio), (word, few, some)) ->
        { small; big; ratio; word; few; some })
      (pair
         (triple (int_range (-5) 5)
            (map Int64.of_int (int_range (-2) 2))
            (map (fun n -> float_of_int n /. 8.) (int_range (-2) 10)))
         (triple
            (string_size ~gen:(char_range 'a' 'c') (int_bound 3))
            (list_size (int_bound 3) nat_small)
            (map
               (List.mapi (fun i v -> ("k" ^ string_of_int i, v)))
               (list_size (int_bound 2) nat_small))))
  in
  let equal a b =
    Int.equal a.small b.small && Int64.equal a.big b.big
    && Float.equal a.ratio b.ratio
    && String.equal a.word b.word
    && List.equal Int.equal a.few b.few
    && List.equal
         (fun (k, v) (k', v') -> String.equal k k' && Int.equal v v')
         a.some b.some
  in
  QCheck.Test.make ~count:2000
    ~name:"what encode writes within its bounds, decode reads back as itself"
    (QCheck.make bounded) (fun v ->
      match J.Json.encode bounded_shape v with
      | Error { code = J.Unwritable.Out_of_bounds; _ } -> true
      | Error e -> QCheck.Test.fail_report (J.Unwritable.to_string e)
      | Ok s -> (
          match J.Json.decode bounded_shape s with
          | Ok w -> equal v w || QCheck.Test.fail_reportf "%s read otherwise" s
          | Error ps -> QCheck.Test.fail_report (P.list_to_string ps)))

(* An object, a union, a map and a tuple, written and read back: what is
   read is written as it was. *)
type mark = Dot | Note of { text : string } [@@deriving wiretype]

type sample = {
  id : int;
  tags : (string * int) list; [@dict]
  at : int * float;
  mark : mark;
  label : string option;
}
[@@deriving wiretype]

let descriptions_round_trip =
  let open QCheck.Gen in
  let mark =
    oneof [ return Dot; map (fun text -> Note { text }) (unicode 6) ]
  in
  let tags =
    map
      (List.sort_uniq (fun (a, _) (b, _) -> String.compare a b))
      (list_size (int_bound 4) (pair (unicode 4) nat_small))
  in
  let sample =
    map
      (fun (id, tags, at, (mark, label)) -> { id; tags; at; mark; label })
      (quad int tags
         (pair int (float_bound_inclusive 1e9))
         (pair mark (option (unicode 6))))
  in
  QCheck.Test.make ~count:2000 ~name:"a description reads back what it writes"
    (QCheck.make sample) (fun v ->
      match written sample_shape v with
      | Error m -> QCheck.Test.fail_report m
      | Ok s -> (
          match J.Json.decode sample_shape s with
          | Error ps -> QCheck.Test.fail_report (P.list_to_string ps)
          | Ok w ->
              Result.equal ~ok:String.equal ~error:String.equal (Ok s)
                (written sample_shape w)))

(* Options nested every way the combinators allow: each description is
   refused where it is built exactly where an option is over what writes
   null for a value of its own, and reads back every value it writes
   otherwise. *)
type recipe =
  | Int
  | Unit
  | Json
  | Option of recipe
  | List of recipe
  | Map of recipe
  | Optional of recipe  (** an [opt_mem] *)
  | Defaulted of recipe  (** a [mem ~absent] *)
  | Kind of recipe

let rec recipe_to_string = function
  | Int -> "int"
  | Unit -> "unit"
  | Json -> "json"
  | Option r -> "option (" ^ recipe_to_string r ^ ")"
  | List r -> "list (" ^ recipe_to_string r ^ ")"
  | Map r -> "map (" ^ recipe_to_string r ^ ")"
  | Optional r -> "opt_mem (" ^ recipe_to_string r ^ ")"
  | Defaulted r -> "mem ~absent (" ^ recipe_to_string r ^ ")"
  | Kind r -> "kind (" ^ recipe_to_string r ^ ")"

let rec writes_null = function
  | Unit | Json | Option _ -> true
  | Kind r -> writes_null r
  | Int | List _ | Map _ | Optional _ | Defaulted _ -> false

let rec lossy = function
  | Int | Unit | Json -> false
  | Option r | Optional r -> writes_null r || lossy r
  | List r | Map r | Defaulted r | Kind r -> lossy r

type described =
  | D : {
      shape : 'a J.t;
      gen : 'a QCheck.Gen.t;
      equal : 'a -> 'a -> bool;
    }
      -> described

let rec described =
  let open QCheck.Gen in
  let one obj = J.Object.(obj |> finish) in
  function
  | Int -> D { shape = J.int; gen = int_small; equal = Int.equal }
  | Unit ->
      D { shape = J.null (); gen = return (); equal = (fun () () -> true) }
  | Json ->
      D
        {
          shape = J.Value.shape;
          gen =
            oneof_list
              [
                V.Null;
                V.Bool true;
                V.Number 1.;
                V.String "a";
                V.Array [ V.Null ];
              ];
          equal = V.equal;
        }
  | Option r ->
      let (D d) = described r in
      D
        {
          shape = J.nullable d.shape;
          gen = option d.gen;
          equal = Option.equal d.equal;
        }
  | List r ->
      let (D d) = described r in
      D
        {
          shape = J.list d.shape;
          gen = list_size (int_bound 3) d.gen;
          equal = List.equal d.equal;
        }
  | Map r ->
      let (D d) = described r in
      D
        {
          shape = J.dict ~key:J.string ~value:d.shape ();
          gen =
            map
              (List.mapi (fun i v -> ("k" ^ string_of_int i, v)))
              (list_size (int_bound 3) d.gen);
          equal =
            List.equal (fun (a, x) (b, y) -> String.equal a b && d.equal x y);
        }
  | Optional r ->
      let (D d) = described r in
      D
        {
          shape =
            one (J.Object.map Fun.id |> J.Object.opt_mem "a" d.shape ~enc:Fun.id);
          gen = option d.gen;
          equal = Option.equal d.equal;
        }
  | Defaulted r ->
      let (D d) = described r in
      let absent = generate1 ~rand:(Random.State.make [| 0 |]) d.gen in
      D
        {
          shape =
            one
              (J.Object.map Fun.id
              |> J.Object.mem "a" ~absent d.shape ~enc:Fun.id);
          gen = d.gen;
          equal = d.equal;
        }
  | Kind r ->
      let (D d) = described r in
      D
        {
          shape = J.map ~kind:"k" ~parse:Fun.id ~print:Fun.id d.shape;
          gen = d.gen;
          equal = d.equal;
        }

let options_round_trip =
  let open QCheck.Gen in
  let recipe =
    sized_size (int_bound 4)
      (fix (fun self n ->
           let leaf = oneof_list [ Int; Unit; Json ] in
           if n = 0 then leaf
           else
             let inner = self (n - 1) in
             oneof
               [
                 leaf;
                 map (fun r -> Option r) inner;
                 map (fun r -> List r) inner;
                 map (fun r -> Map r) inner;
                 map (fun r -> Optional r) inner;
                 map (fun r -> Defaulted r) inner;
                 map (fun r -> Kind r) inner;
               ]))
  in
  QCheck.Test.make ~count:2000
    ~name:
      "an option, wherever it nests, reads back what it writes or is refused"
    (QCheck.make ~print:(fun (r, _) -> recipe_to_string r) (pair recipe int))
    (fun (r, seed) ->
      match described r with
      | exception Invalid_argument m ->
          lossy r || QCheck.Test.fail_reportf "refused: %s" m
      | D d ->
          ((not (lossy r)) || QCheck.Test.fail_report "built")
          && List.for_all
               (fun v ->
                 match J.Json.encode d.shape v with
                 | Error e -> QCheck.Test.fail_report (J.Unwritable.to_string e)
                 | Ok s -> (
                     match J.Json.decode d.shape s with
                     | Ok w ->
                         d.equal v w
                         || QCheck.Test.fail_reportf "%s read back otherwise" s
                     | Error ps -> QCheck.Test.fail_report (P.list_to_string ps)
                     ))
               (generate ~rand:(Random.State.make [| seed |]) ~n:20 d.gen))

(* A tuple is a JSON array of exactly its items, each by its own description:
   another length is the list's problem, a wrong item its own at its index. *)
type waypoint = { at : int * int; label : string * float } [@@deriving wiretype]

let tuples () =
  let pair = J.tuple2 J.int J.string in
  Alcotest.(check (result (pair int string) reject))
    "read"
    (Ok (1, "a"))
    (J.Json.decode pair {|[1, "a"]|});
  Alcotest.(check (result string string))
    "written" (Ok {|[1,"a"]|})
    (written pair (1, "a"));
  Alcotest.(check (list problem))
    "too few"
    [ ("", "too_few") ]
    (problems "[1]" pair);
  Alcotest.(check (list problem))
    "too many"
    [ ("", "too_many") ]
    (problems {|[1, "a", 3]|} pair);
  Alcotest.(check (list problem))
    "a wrong item, at its index"
    [ ("[0]", "unexpected_type") ]
    (problems {|["x", "a"]|} pair);
  Alcotest.(check (list problem))
    "not a list"
    [ ("", "unexpected_type") ]
    (problems "{}" pair);
  Alcotest.(check (result string string))
    "three, and any length built as an object is" (Ok {|[1,2.5,true]|})
    (written (J.tuple3 J.int J.number J.bool) (1, 2.5, true));
  Alcotest.(check (result string string))
    "derived" (Ok {|{"at":[3,4],"label":["tengen",0.5]}|})
    (Result.bind
       (Result.map_error
          (fun _ -> "refused")
          (J.Json.decode waypoint_shape {|{"at":[3,4],"label":["tengen",0.5]}|}))
       (written waypoint_shape));
  let ctx = J.Schema.create () in
  let t = J.Schema.walk ctx J.Schema.Encode ~at:"pair" pair in
  Alcotest.(check string)
    "its JSON Schema"
    {|{"type":"array","prefixItems":[{"type":"integer"},{"type":"string"}],"minItems":2,"maxItems":2}|}
    (V.to_string (J.Schema.Json_schema.of_t t));
  Alcotest.(check string)
    "its zod" "z.tuple([z.int(), z.string()])" (J.Schema.Zod.of_t t)

(* A map is a JSON object read as its members, in order: a wrong value is a
   problem at its member, a wrong name one at the name, and a name given twice
   is refused both ways. *)
type ledger = {
  scores : (string * int) list; [@dict] [@min_properties 1]
  by_side : ((side * float) list[@dict]) option;
}
[@@deriving wiretype]

let dicts () =
  let scores = J.dict ~key:J.string ~value:J.int () in
  Alcotest.(check (result (list (pair string int)) reject))
    "read, in the document's order"
    (Ok [ ("b", 2); ("a", 1) ])
    (J.Json.decode scores {|{"b":2,"a":1}|});
  Alcotest.(check (result string string))
    "written, in the list's order" (Ok {|{"b":2,"a":1}|})
    (written scores [ ("b", 2); ("a", 1) ]);
  Alcotest.(check (result string string)) "empty" (Ok "{}") (written scores []);
  Alcotest.(check (list problem))
    "a wrong value, at its member"
    [ ("a", "unexpected_type"); ("c", "unexpected_type") ]
    (problems {|{"a":"x","b":1,"c":null}|} scores);
  Alcotest.(check (list problem))
    "a name given twice"
    [ ("a", "repeated_member") ]
    (problems {|{"a":1,"a":2}|} scores);
  Alcotest.(check bool)
    "a name written twice" true
    (Result.is_error (written scores [ ("a", 1); ("a", 2) ]));
  Alcotest.(check (list problem))
    "a name its key spells as another given before it, which writing refuses"
    [ ("01890A5D-AC96-7A3B-9E5A-5F1C2A7B8C9D", "repeated_member") ]
    (problems
       {|{"01890a5d-ac96-7a3b-9e5a-5f1c2a7b8c9d":1,"01890A5D-AC96-7A3B-9E5A-5F1C2A7B8C9D":2}|}
       (J.dict ~key:(J.uuid ()) ~value:J.int ()));
  Alcotest.(check (list problem))
    "and an instant at another offset"
    [ ({|["2026-01-01T01:00:00+01:00"]|}, "repeated_member") ]
    (problems {|{"2026-01-01T00:00:00Z":1,"2026-01-01T01:00:00+01:00":2}|}
       (J.dict ~key:J.instant ~value:J.int ()));
  Alcotest.(check (list problem))
    "not an object"
    [ ("", "unexpected_type") ]
    (problems "[]" scores);
  Alcotest.(check (list problem))
    "a name its kind refuses, at the name"
    [ ("nope[name]", "malformed") ]
    (problems {|{"nope":true}|} (J.dict ~key:(J.uuid ()) ~value:J.bool ()));
  Alcotest.(check (list problem))
    "a name that is not a word, and a value wrong beside it"
    [ ("purple[name]", "unknown_word"); ("white_side", "unexpected_type") ]
    (problems {|{"purple":1,"white_side":"x"}|}
       (J.dict ~key:side_shape ~value:J.int ()));
  Alcotest.(check (list problem))
    "a name too long"
    [ ("abc[name]", "too_long") ]
    (problems {|{"abc":1}|}
       (J.dict ~key:(J.string_bounded ~max_length:2 ()) ~value:J.int ()));
  let bounded =
    J.dict ~min_properties:1 ~max_properties:2 ~key:J.string ~value:J.int ()
  in
  Alcotest.(check (list problem))
    "too few"
    [ ("", "too_few") ]
    (problems "{}" bounded);
  Alcotest.(check (list problem))
    "too many"
    [ ("", "too_many") ]
    (problems {|{"a":1,"b":2,"c":3}|} bounded);
  Alcotest.(check bool)
    "a key not written as text" true
    (Result.is_error (written (J.dict ~key:J.int ~value:J.int ()) [ (1, 1) ]));
  Alcotest.(check (result string string))
    "derived" (Ok {|{"scores":{"x":1},"by_side":{"black_side":0.5}}|})
    (Result.bind
       (Result.map_error
          (fun _ -> "refused")
          (J.Json.decode ledger_shape
             {|{"scores":{"x":1},"by_side":{"black_side":0.5}}|}))
       (written ledger_shape));
  Alcotest.(check (list problem))
    "derived, bounded"
    [ ("scores", "too_few") ]
    (problems {|{"scores":{}}|} ledger_shape);
  let schema t =
    let ctx = J.Schema.create () in
    let s = J.Schema.walk ctx J.Schema.Encode ~at:"map" t in
    ( V.to_string (J.Schema.Json_schema.of_t s),
      J.Schema.Zod.of_t s,
      List.map J.Schema.error_to_string (J.Schema.errors ctx) )
  in
  let json, zod, errors = schema scores in
  Alcotest.(check string)
    "its JSON Schema"
    {|{"type":"object","additionalProperties":{"type":"integer"}}|} json;
  Alcotest.(check string) "its zod" "z.record(z.string(), z.int())" zod;
  Alcotest.(check (list string)) "no error" [] errors;
  let json, _, _ = schema (J.dict ~key:(J.uuid ()) ~value:J.bool ()) in
  Alcotest.(check string)
    "its names' kind"
    {|{"type":"object","additionalProperties":{"type":"boolean"},"propertyNames":{"type":"string","format":"uuid"}}|}
    json;
  let json, zod, _ = schema bounded in
  Alcotest.(check string)
    "its bounds"
    {|{"type":"object","additionalProperties":{"type":"integer"},"minProperties":1,"maxProperties":2}|}
    json;
  Alcotest.(check string)
    "its bounds in zod"
    "z.record(z.string(), z.int()).check(z.refine((o) => Object.keys(o).length \
     >= 1), z.refine((o) => Object.keys(o).length <= 2))"
    zod;
  let _, zod, _ = schema (J.dict ~key:side_shape ~value:J.int ()) in
  Alcotest.(check string)
    "keyed by an enum, only the words it has"
    {|z.partialRecord(z.enum(["black_side", "white_side", "not_a_side"]), z.int())|}
    zod;
  let _, _, errors = schema (J.dict ~key:J.int ~value:J.int ()) in
  Alcotest.(check int) "a key that is not text" 1 (List.length errors)

(* ------------------------------------------------------------------ *)
(* Internationalised hosts, by Unicode's own conformance file *)

(* IdnaTestV2 (Unicode 15.0.0, idna-test/): each line a source, what UTS #46
   makes of it and the errors it finds. A browser's URL parser runs it with no
   hyphen rules, no STD3 rules and no DNS lengths, so those errors are
   dropped, and the rows are then read both ways: an ASCII host the standard
   refuses, [J.uri] refuses; one it takes, [J.uri] takes -- unless it is
   one of the two places [J.uri] is stricter, a joiner or a code point that
   may not be in NFC, which the row checks in Unicode's own file, or a label
   that decodes to one beginning [xn--], which UTS #46 has refused since
   15.1 and browsers with it, though this file of 15.0 takes it. *)
let ignored = [ "V2"; "V3"; "U1"; "A4_1"; "A4_2"; "X3"; "X4_2" ]

let unescape s =
  let b = Buffer.create (String.length s) in
  let n = String.length s in
  let rec go i =
    if i >= n then ()
    else if s.[i] = '\\' && i + 1 < n && s.[i + 1] = 'u' && i + 5 < n then (
      Buffer.add_utf_8_uchar b
        (Uchar.of_int (int_of_string ("0x" ^ String.sub s (i + 2) 4)));
      go (i + 6))
    else if s.[i] = '\\' && i + 2 < n && s.[i + 1] = 'x' && s.[i + 2] = '{' then (
      let j = String.index_from s i '}' in
      Buffer.add_utf_8_uchar b
        (Uchar.of_int (int_of_string ("0x" ^ String.sub s (i + 3) (j - i - 3))));
      go (j + 1))
    else (
      Buffer.add_char b s.[i];
      go (i + 1))
  in
  go 0;
  Buffer.contents b

let codes s =
  let s = String.trim s in
  if String.length s < 2 then []
  else
    List.filter
      (fun c -> not (String.equal c ""))
      (String.split_on_char ' '
         (String.map
            (function ',' -> ' ' | c -> c)
            (String.sub s 1 (String.length s - 2))))

let code_points s =
  let rec go i acc =
    if i >= String.length s then List.rev acc
    else
      let d = String.get_utf_8_uchar s i in
      go
        (i + Uchar.utf_decode_length d)
        (Uchar.to_int (Uchar.utf_decode_uchar d) :: acc)
  in
  go 0 []

(* A line of Unicode's data files with its comment, from a [#] on, cut. *)
let without_comment line =
  match String.index_opt line '#' with
  | Some i -> String.sub line 0 i
  | None -> line

let not_nfc =
  lazy
    (List.filter_map
       (fun line ->
         match String.split_on_char ';' (without_comment line) with
         | [ range; prop; value ]
           when String.equal (String.trim prop) "NFC_QC"
                && List.mem (String.trim value) [ "N"; "M" ] ->
             let range = String.trim range in
             Some
               (match String.split_on_char '.' range with
               | [ a; ""; b ] ->
                   (int_of_string ("0x" ^ a), int_of_string ("0x" ^ b))
               | _ ->
                   (int_of_string ("0x" ^ range), int_of_string ("0x" ^ range)))
         | _ -> None)
       (String.split_on_char '\n'
          (In_channel.with_open_bin
             "../src/unicode/DerivedNormalizationProps.txt" In_channel.input_all)))

(* Code points by their status in IdnaMappingTable, as the test reads it. *)
let statuses =
  lazy
    (List.filter_map
       (fun line ->
         match String.split_on_char ';' (without_comment line) with
         | range :: status :: _ when not (String.equal (String.trim range) "")
           ->
             let range = String.trim range in
             let lo, hi =
               match String.split_on_char '.' range with
               | [ a; ""; b ] ->
                   (int_of_string ("0x" ^ a), int_of_string ("0x" ^ b))
               | _ ->
                   (int_of_string ("0x" ^ range), int_of_string ("0x" ^ range))
             in
             Some (lo, hi, String.trim status)
         | _ -> None)
       (String.split_on_char '\n'
          (In_channel.with_open_bin "../src/unicode/IdnaMappingTable.txt"
             In_channel.input_all)))

let status c =
  match
    List.find_opt (fun (lo, hi, _) -> c >= lo && c <= hi) (Lazy.force statuses)
  with
  | Some (_, _, s) -> s
  | None -> "disallowed"

(* A V6 the file finds only because it applies the STD3 rules, which a
   browser does not: every code point valid but for them. *)
let std3_only unicode =
  let cps = List.filter (fun c -> c <> 0x2E) (code_points unicode) in
  List.for_all
    (fun c ->
      List.mem (status c) [ "valid"; "deviation"; "disallowed_STD3_valid" ])
    cps
  && List.exists (fun c -> String.equal (status c) "disallowed_STD3_valid") cps

(* Refused where a browser takes it: a joiner, a code point that may not be
   in NFC, a label already in [xn--], and an A-label past DNS's 63 octets. *)
let stricter unicode ascii_n =
  List.exists (fun l -> String.length l > 63) (String.split_on_char '.' ascii_n)
  || List.exists
       (fun c ->
         c = 0x200C || c = 0x200D
         || List.exists
              (fun (lo, hi) -> c >= lo && c <= hi)
              (Lazy.force not_nfc))
       (code_points unicode)
  || List.exists
       (fun l -> String.starts_with ~prefix:"xn--" l)
       (String.split_on_char '.' unicode)

let plain_host h =
  let h =
    if String.ends_with ~suffix:"." h then String.sub h 0 (String.length h - 1)
    else h
  in
  let labels = String.split_on_char '.' h in
  List.for_all
    (fun l ->
      String.length l > 0
      && String.for_all
           (function 'a' .. 'z' | '0' .. '9' | '-' | '_' -> true | _ -> false)
           l)
    labels
  &&
  match List.rev labels with
  | last :: _ -> not (match last.[0] with '0' .. '9' -> true | _ -> false)
  | [] -> false

let ascii s = String.for_all (fun c -> Char.code c < 0x80) s

let takes host =
  Result.is_ok
    (J.Json.decode J.uri (V.to_string (V.String ("http://" ^ host ^ "/"))))

let idna_rows () =
  let lines =
    String.split_on_char '\n'
      (In_channel.with_open_bin "idna-test/IdnaTestV2.txt" In_channel.input_all)
  in
  let refused = ref 0 and taken = ref 0 in
  List.iter
    (fun line ->
      let line = without_comment line in
      match List.map String.trim (String.split_on_char ';' line) with
      | source :: unicode :: ustatus :: ascii_n :: astatus :: _ ->
          let source = unescape source in
          let unicode =
            if String.equal unicode "" then source else unescape unicode
          in
          let ustatus = codes ustatus in
          let ascii_n =
            if String.equal ascii_n "" then unicode else unescape ascii_n
          in
          let astatus =
            if String.equal astatus "" then ustatus else codes astatus
          in
          let errors =
            List.filter (fun c -> not (List.mem c ignored)) astatus
          in
          let errors =
            match errors with
            | [ "V6" ] when std3_only unicode -> []
            | errors -> errors
          in
          if (match errors with [] -> false | _ :: _ -> true) && ascii source
          then begin
            incr refused;
            if takes source then
              Alcotest.failf "%S is refused by UTS #46 (%s) and taken" source
                (String.concat " " errors)
          end
          else if
            (match errors with [] -> true | _ :: _ -> false)
            && ascii ascii_n && plain_host ascii_n
            && not (stricter unicode ascii_n)
          then begin
            incr taken;
            if not (takes ascii_n) then
              Alcotest.failf "%S (%s) is taken by UTS #46 and refused" ascii_n
                unicode
          end
      | _ -> ())
    lines;
  Alcotest.(check bool)
    (Printf.sprintf "rows read both ways: %d refused, %d taken" !refused !taken)
    true
    (!refused > 1000 && !taken > 400)

(* The bytes a document is written as: minified, a double in the fewest
   digits that read back as itself, and text escaped as RFC 8259 asks. *)
let bytes () =
  let enc v = written J.Value.shape v in
  Alcotest.(check (result string string))
    "numbers" (Ok "[0.1,0.30000000000000004,3,-0,1e+21]")
    (enc
       (V.Array
          (List.map (fun f -> V.Number f) [ 0.1; 0.1 +. 0.2; 3.; -0.; 1e21 ])));
  Alcotest.(check (result string string))
    "escapes" (Ok {|"q\"b\\n\nc\u0001d\u007Fé"|})
    (enc (V.String "q\"b\\n\nc\001d\127é"));
  Alcotest.(check (result string string))
    "an int past 2^53, as its digits" (Ok "9007199254740993")
    (written J.int 9007199254740993)

(* A value as one text: a scalar's JSON, a string's unquoted, read by the
   description a body's member is read by. *)
let text_codes d s =
  match J.of_text d s with
  | Ok _ -> []
  | Error ps -> List.map (fun (p : P.t) -> P.code_to_string p.code) ps

let texts () =
  let read what d s expected =
    Alcotest.(check (result int (list string)))
      what expected
      (Result.map_error
         (List.map (fun (p : P.t) -> P.code_to_string p.code))
         (J.of_text d s))
  in
  read "digits" J.int "20" (Ok 20);
  read "a negative" J.int "-3" (Ok (-3));
  read "an exponent, whole" J.int "1e3" (Ok 1000);
  read "a leading zero is no JSON number" J.int "007"
    (Error [ "unexpected_type" ]);
  read "a plus is no JSON number" J.int "+3" (Error [ "unexpected_type" ]);
  read "a space is no part of a number" J.int " 3" (Error [ "unexpected_type" ]);
  read "a word" J.int "many" (Error [ "unexpected_type" ]);
  read "a fraction" J.int "2.5" (Error [ "unexpected_type" ]);
  read "nothing" J.int "" (Error [ "unexpected_type" ]);
  read "within its bounds" (J.int_bounded ~min:1 ~max:100 ()) "100" (Ok 100);
  read "above them"
    (J.int_bounded ~min:1 ~max:100 ())
    "101" (Error [ "too_large" ]);
  read "below them" (J.int_bounded ~min:1 ()) "0" (Error [ "too_small" ]);
  read "every bound broken"
    (J.int_bounded ~max:10 ~multiple_of:5 ())
    "12"
    (Error [ "too_large"; "not_a_multiple" ]);
  Alcotest.(check (result (float 0.) (list string)))
    "a number" (Ok 2.5e-4)
    (Result.map_error (fun _ -> [ "?" ]) (J.of_text J.number "2.5e-4"));
  Alcotest.(check (list string))
    "infinity is no number" [ "unexpected_type" ]
    (text_codes J.number "inf");
  Alcotest.(check (result bool (list string)))
    "true" (Ok true)
    (Result.map_error (fun _ -> [ "?" ]) (J.of_text J.bool "true"));
  Alcotest.(check (list string))
    "a capital is no boolean" [ "unexpected_type" ] (text_codes J.bool "True");
  let string what d s expected =
    Alcotest.(check (result string (list string)))
      what expected
      (Result.map_error
         (List.map (fun (p : P.t) -> P.code_to_string p.code))
         (J.of_text d s))
  in
  string "text" J.string "Kim Li" (Ok "Kim Li");
  string "digits are text to a string" J.string "20" (Ok "20");
  string "so is true" J.string "true" (Ok "true");
  string "so is null" J.string "null" (Ok "null");
  string "a quote is a quote" J.string {|say "hi"\n|} (Ok {|say "hi"\n|});
  string "empty" J.string "" (Ok "");
  string "a length in code points"
    (J.string_bounded ~max_length:2 ())
    "éé" (Ok "éé");
  string "too long"
    (J.string_bounded ~max_length:2 ())
    "ééé" (Error [ "too_long" ]);
  string "not UTF-8" J.string "\xff" (Error [ "malformed" ]);
  string "a kind over text" J.uri "https://example.com/a"
    (Ok "https://example.com/a");
  Alcotest.(check (list string)) "an enum's word" [] (text_codes colour "white");
  Alcotest.(check (list string))
    "a word it has not" [ "unknown_word" ] (text_codes colour "blue");
  Alcotest.(check (list string)) "a date" [] (text_codes J.date "2026-09-30");
  Alcotest.(check (list string))
    "no date" [ "malformed" ]
    (text_codes J.date "2026-02-30");
  Alcotest.(check (list string))
    "a UUID" []
    (text_codes (J.uuid ()) "3f2504e0-4f89-41d3-9a0c-0305e82c3301");
  Alcotest.(check (list string))
    "an object reads no text" [ "unexpected_type" ]
    (text_codes
       (J.Object.map (fun x -> x)
       |> J.Object.mem "x" J.int ~enc:Fun.id
       |> J.Object.finish)
       "{}");
  Alcotest.(check (list string))
    "what a number must be, and not what it was not"
    [ "This must be a whole number." ]
    (match J.of_text J.int "many" with
    | Ok _ -> []
    | Error ps -> List.map (fun (p : P.t) -> p.message) ps)

let texts_written () =
  let text d v = Result.map_error J.Unwritable.to_string (J.to_text d v) in
  Alcotest.(check (result string string)) "a number" (Ok "20") (text J.int 20);
  Alcotest.(check (result string string))
    "a float, shortest" (Ok "0.1") (text J.number 0.1);
  Alcotest.(check (result string string))
    "a string, unquoted" (Ok {|say "hi"|})
    (text J.string {|say "hi"|});
  Alcotest.(check (result string string))
    "an enum's word" (Ok "black") (text colour Black);
  Alcotest.(check (result string string))
    "a date" (Ok "2026-09-30")
    (text J.date (2026, 9, 30));
  Alcotest.(check bool)
    "outside its bounds, refused" true
    (Result.is_error (J.to_text (J.int_bounded ~max:10 ()) 11));
  let unspellable d v =
    match J.to_text d v with
    | Ok t -> "written " ^ t
    | Error (u : J.Unwritable.t) -> J.Unwritable.code_to_string u.code
  in
  Alcotest.(check (list string))
    "null, a list and an object, which no text holds, refused"
    [ "unspellable"; "unspellable"; "unspellable"; "written 3"; "written true" ]
    [
      unspellable (J.nullable J.string) None;
      unspellable (J.list J.int) [ 1 ];
      unspellable J.Value.shape (V.Object []);
      unspellable (J.nullable J.int) (Some 3);
      unspellable J.bool true;
    ]

(* What is written as text reads back as itself. *)
let texts_round_trip =
  QCheck.Test.make ~count:1000 ~name:"a value written as text reads back"
    QCheck.(
      quad int (map Int64.float_of_bits int64) string_printable (option bool))
    (fun (n, f, s, b) ->
      let back d v =
        match J.to_text d v with
        | Error _ -> None
        | Ok t -> Result.to_option (J.of_text d t)
      in
      Option.equal Int.equal (back J.int n) (Some n)
      && ((not (Float.is_finite f))
         || Option.equal Float.equal (back J.number f) (Some f))
      && Option.equal String.equal (back J.string s) (Some s)
      (* None is null, which no text holds: refused, never read as another. *)
      && Option.equal (Option.equal Bool.equal)
           (back (J.nullable J.bool) b)
           (Option.map Option.some b))

let test_numbers_are_written_as_typed () =
  match
    written
      Wiretype.(list number)
      [ 0.1; 7.5; -0.76; 1.0; -0.; 0.1 +. 0.2; 1. /. 3.; 1e21; 5e-324 ]
  with
  | Error m -> Alcotest.fail m
  | Ok s ->
      Alcotest.(check string)
        "each read back as it was"
        {|[0.1,7.5,-0.76,1,-0,0.30000000000000004,0.3333333333333333,1e+21,5e-324]|}
        s

(* Every finite double reads back as itself. *)
let test_a_number_reads_back_as_itself =
  QCheck.Test.make ~count:5000 ~name:"a number reads back as itself"
    QCheck.(map Int64.float_of_bits int64)
    (fun f ->
      QCheck.assume (Float.is_finite f);
      match written Wiretype.number f with
      | Ok s -> Float.equal (float_of_string s) f
      | Error m -> QCheck.Test.fail_report m)

(* The encoder's buffer is smaller than an answer can be, so a value
   several times its size, with an escape at every few bytes, comes out
   whole wherever a boundary falls. *)
let test_a_value_longer_than_the_buffer () =
  let times n s = String.concat "" (List.init n (fun _ -> s)) in
  match written Wiretype.string (times 600 {|ab"cd|}) with
  | Error m -> Alcotest.fail m
  | Ok s ->
      Alcotest.(check string)
        "every byte"
        ({|"|} ^ times 600 {|ab\"cd|} ^ {|"|})
        s

(* ------------------------------------------------------------------ *)
(* A double's spelling *)

let spell f =
  match written J.number f with Ok s -> s | Error e -> Alcotest.fail e

(* A number's significant digits, whatever its layout: [1.50e+3] is [15]. *)
let significant s =
  let mantissa =
    match String.index_opt s 'e' with Some i -> String.sub s 0 i | None -> s
  in
  let d = String.concat "" (String.split_on_char '.' mantissa) in
  let d =
    if String.length d > 0 && d.[0] = '-' then
      String.sub d 1 (String.length d - 1)
    else d
  in
  let rec strip_lead i =
    if i < String.length d && d.[i] = '0' then strip_lead (i + 1) else i
  in
  let d = String.sub d (strip_lead 0) (String.length d - strip_lead 0) in
  let rec strip_trail n =
    if n > 0 && d.[n - 1] = '0' then strip_trail (n - 1) else n
  in
  String.sub d 0 (strip_trail (String.length d))

(* The fewest digits that read back, found by asking every precision. *)
let brute f =
  let rec go p =
    let s = Printf.sprintf "%.*g" p f in
    if p >= 17 || Float.equal (float_of_string s) f then s else go (p + 1)
  in
  go 1

(* The spelling before the printer was ours: sixteen digits, or seventeen. *)
let formatter f =
  let s = Printf.sprintf "%.16g" f in
  if Float.equal (float_of_string s) f then s else Printf.sprintf "%.17g" f

let judged f =
  let ours = spell f in
  Float.equal (float_of_string ours) f
  && String.length (significant ours) <= String.length (significant (brute f))
  && (String.length (significant ours) < String.length (significant (brute f))
     || String.equal (significant ours) (significant (brute f)))
  && (String.length (significant ours)
      <> String.length (significant (formatter f))
     || String.equal ours (formatter f))

let finite =
  QCheck.(
    make ~print:(Printf.sprintf "%h") (Gen.map Int64.float_of_bits Gen.int64))

let test_a_double_is_spelt_shortest =
  QCheck.Test.make ~count:200_000
    ~name:"a double's digits are its fewest, as a search for them finds" finite
    (fun f ->
      QCheck.assume
        (Float.is_finite f && not (Float.is_integer f && Float.abs f < 0x1p53));
      judged f)

(* Every binary exponent a double has, at its smallest, its largest and a
   middle mantissa, and each of those a bit either side. *)
let every_exponent () =
  for e = 0 to 2046 do
    List.iter
      (fun m ->
        let bits = Int64.logor (Int64.shift_left (Int64.of_int e) 52) m in
        List.iter
          (fun b ->
            let f = Int64.float_of_bits b in
            if
              Float.is_finite f
              && not (Float.is_integer f && Float.abs f < 0x1p53)
            then
              if not (judged f) then
                Alcotest.failf "%h is spelt %s; the fewest digits are %s" f
                  (spell f) (brute f))
          [ bits; Int64.succ bits; Int64.pred bits ])
      [ 1L; 0x8_0000_0000_0000L; 0xF_FFFF_FFFF_FFFFL ]
  done

let spellings_known () =
  List.iter
    (fun (f, s) -> Alcotest.(check string) s s (spell f))
    [
      (5e-324, "5e-324");
      (Float.max_float, "1.7976931348623157e+308");
      (Float.min_float, "2.2250738585072014e-308");
      (0.1, "0.1");
      (0.1 +. 0.2, "0.30000000000000004");
      (1. /. 3., "0.3333333333333333");
      (1e21, "1e+21");
      (123456789012345680., "1.2345678901234568e+17");
      (1e-5, "1e-05");
      (0.0001, "0.0001");
      (-2.5, "-2.5");
      (-0., "-0");
      (9007199254740993., "9007199254740992");
    ]

(* The reader is held to JSONTestSuite whole, so a text it reads back as the
   value written is JSON. *)
let any_value_read_back =
  let open QCheck in
  let rec gen n =
    Gen.(
      if n <= 0 then
        oneof
          [
            return V.Null;
            map (fun b -> V.Bool b) bool;
            map (fun i -> V.Number (float_of_int i)) int_small;
            map (fun f -> V.Number f) (float_bound_inclusive 1e6);
            map (fun i -> V.Int i) int64;
            map (fun s -> V.String s) (unicode 8);
          ]
      else
        oneof_weighted
          [
            (3, gen 0);
            (1, map (fun l -> V.Array l) (list_size (int_bound 4) (gen (n / 2))));
            ( 1,
              map
                (fun l ->
                  V.Object
                    (List.sort_uniq (fun (a, _) (b, _) -> String.compare a b) l))
                (list_size (int_bound 4) (pair (unicode 4) (gen (n / 2)))) );
          ])
  in
  Test.make ~count:500 ~name:"any value written reads back as itself"
    (make ~print:V.to_string (Gen.sized gen))
    (fun v ->
      match written J.Value.shape v with
      | Error _ -> false
      | Ok s -> (
          match J.Json.decode J.Value.shape s with
          | Ok w -> V.equal v w
          | Error _ -> false))

(* ------------------------------------------------------------------ *)
(* JSON Lines *)

type entry = { n : int; what : string }

let entry =
  J.Object.map (fun n what -> { n; what })
  |> J.Object.mem "n" J.int ~enc:(fun e -> e.n)
  |> J.Object.mem "what" J.string ~enc:(fun e -> e.what)
  |> J.Object.finish

let read_lines ?max_problems text =
  List.map
    (function
      | Ok e -> Printf.sprintf "%d %s" e.n e.what
      | Error ps -> P.list_to_string ps)
    (J.Json.decode_lines ?max_problems entry text)

let journal n ~bad =
  String.concat ""
    (List.init n (fun i ->
         if i + 1 = bad then {|{"n": 41, "what": 7}|} ^ "\n"
         else Printf.sprintf {|{"n": %d, "what": "w"}|} (i + 1) ^ "\n"))

let lines_rows () =
  let check name expected text =
    Alcotest.(check (list string)) name expected (read_lines text)
  in
  check "a line each, the last with its newline" [ "1 a"; "2 b" ]
    "{\"n\": 1, \"what\": \"a\"}\n{\"n\": 2, \"what\": \"b\"}\n";
  check "the last without one" [ "1 a"; "2 b" ]
    "{\"n\": 1, \"what\": \"a\"}\n{\"n\": 2, \"what\": \"b\"}";
  check "CR LF" [ "1 a"; "2 b" ]
    "{\"n\": 1, \"what\": \"a\"}\r\n{\"n\": 2, \"what\": \"b\"}\r\n";
  check "blank lines skipped, and counted"
    [ "1 a"; "4:1: what: This is required. (required)" ]
    "\n{\"n\": 1, \"what\": \"a\"}\n  \t\r\n{\"n\": 2}\n\n";
  check "nothing, and nothing but blank lines" [] "";
  check "nothing but blank lines" [] "\n\r\n  \n";
  (let read = read_lines (journal 60 ~bad:41) in
   Alcotest.(check int)
     "a bad line among good ones: every line read" 60 (List.length read);
   Alcotest.(check (list string))
     "and the bad one said at its line"
     [ "41:19: what: This must be text, not a number. (unexpected_type)" ]
     (List.filter (fun l -> String.contains l ':') read));
  check "a line not JSON, alone among good ones"
    [
      "1 a";
      "2:2: the document: This is not JSON: a member's name was expected at \
       byte 23, and the end of the line was found. (syntax)";
      "3 c";
    ]
    "{\"n\": 1, \"what\": \"a\"}\n{\n{\"n\": 3, \"what\": \"c\"}\n";
  check "and the lines after it"
    [ "1 a"; "3:1: what: This is required. (required)" ]
    "{\"n\": 1, \"what\": \"a\"}\r \n{\"n\": 2}\n";
  check "a line holding more than its value"
    [
      "1:23: the document: This is not JSON: the end of the line was expected \
       at byte 22, and 'x' was found. (syntax)";
      "2 b";
    ]
    "{\"n\": 1, \"what\": \"a\"} x\n{\"n\": 2, \"what\": \"b\"}\n";
  check "a line ended by a CR alone counted as JSON's reader counts it"
    [ "1 a"; "3:1: what: This is required. (required)" ]
    "{\"n\": 1, \"what\": \"a\"}\n\r{\"n\": 2}\n";
  match
    J.Json.decode_lines ~max_problems:1 entry
      "{}\n{\"n\": 2, \"what\": \"b\"}\n"
  with
  | [ Error ps; Ok e ] ->
      Alcotest.(check (list string))
        "max_problems for each line"
        [ "required"; "too_many_problems" ]
        (List.map (fun (p : P.t) -> P.code_to_string p.code) ps);
      Alcotest.(check int) "and the next line read" 2 e.n
  | read -> Alcotest.failf "read %d lines" (List.length read)

let lines_written () =
  Alcotest.(check (result string string))
    "one value, and its newline" (Ok "{\"n\":1,\"what\":\"a\"}\n")
    (Result.map_error J.Unwritable.to_string
       (J.Json.encode_line entry { n = 1; what = "a" }));
  Alcotest.(check (result string string))
    "a newline in text escaped, so a value is one line"
    (Ok "{\"n\":1,\"what\":\"a\\nb\"}\n")
    (Result.map_error J.Unwritable.to_string
       (J.Json.encode_line entry { n = 1; what = "a\nb" }))

let lines_round_trip =
  QCheck.Test.make ~count:500 ~name:"lines written read back, one a value"
    QCheck.(list (pair int (string_of Gen.printable)))
    (fun l ->
      let entries = List.map (fun (n, what) -> { n; what }) l in
      let text =
        String.concat ""
          (List.map
             (fun e ->
               match J.Json.encode_line entry e with
               | Ok s -> s
               | Error u -> J.Unwritable.to_string u)
             entries)
      in
      List.equal
        (Result.equal
           ~ok:(fun a b -> a.n = b.n && String.equal a.what b.what)
           ~error:(fun _ _ -> false))
        (List.map Result.ok entries)
        (J.Json.decode_lines entry text))

let () =
  Alcotest.run "wiretype"
    [
      ( "JSON Lines",
        [
          Alcotest.test_case "read" `Quick lines_rows;
          Alcotest.test_case "written" `Quick lines_written;
          QCheck_alcotest.to_alcotest lines_round_trip;
        ] );
      ( "parser",
        [
          Alcotest.test_case "JSONTestSuite" `Quick suite_rows;
          Alcotest.test_case "overflow" `Quick overflow;
          Alcotest.test_case "paths" `Quick paths;
          Alcotest.test_case "strings" `Quick strings;
          Alcotest.test_case "nesting" `Quick nesting;
          Alcotest.test_case "many problems" `Quick many_problems;
        ] );
      ( "descriptions",
        [
          Alcotest.test_case "every problem" `Quick every_problem;
          Alcotest.test_case "places of values" `Quick places_of_values;
          Alcotest.test_case "places of names" `Quick places_of_names;
          Alcotest.test_case "places of unions" `Quick places_of_unions;
          Alcotest.test_case "places of the rest" `Quick places_of_the_rest;
          QCheck_alcotest.to_alcotest places_agree;
          Alcotest.test_case "absent and null" `Quick absent_and_null;
          Alcotest.test_case "options inside options" `Quick nested_options;
          QCheck_alcotest.to_alcotest options_round_trip;
          Alcotest.test_case "unknown members" `Quick unknown;
          Alcotest.test_case "numbers" `Quick numbers;
          Alcotest.test_case "enums" `Quick enums;
          Alcotest.test_case "unions" `Quick unions;
          Alcotest.test_case "tuples" `Quick tuples;
          Alcotest.test_case "maps" `Quick dicts;
          Alcotest.test_case "names" `Quick names;
          Alcotest.test_case "described only as itself" `Quick only_itself;
          Alcotest.test_case "itself, shared between domains" `Quick
            itself_shared;
          Alcotest.test_case "values, tuples and the pieces" `Quick values;
          Alcotest.test_case "integers exact" `Quick exact_integers;
          QCheck_alcotest.to_alcotest every_int64;
          Alcotest.test_case "dates and times" `Quick dates_and_times;
          QCheck_alcotest.to_alcotest date_times_are_instants;
          Alcotest.test_case "malformed descriptions" `Quick
            malformed_descriptions;
        ] );
      ( "text",
        [
          Alcotest.test_case "read" `Quick texts;
          Alcotest.test_case "written" `Quick texts_written;
          QCheck_alcotest.to_alcotest texts_round_trip;
        ] );
      ( "writing",
        [
          Alcotest.test_case "what cannot be written" `Quick unwritable;
          Alcotest.test_case "a union's tag that cannot be written" `Quick
            unwritable_tag;
          Alcotest.test_case "with an indent" `Quick indented;
          QCheck_alcotest.to_alcotest indented_means_the_same;
          QCheck_alcotest.to_alcotest descriptions_round_trip;
          Alcotest.test_case "outside its bounds" `Quick out_of_bounds;
          QCheck_alcotest.to_alcotest bounds_round_trip;
          Alcotest.test_case "bytes" `Quick bytes;
          Alcotest.test_case "numbers as typed" `Quick
            test_numbers_are_written_as_typed;
          QCheck_alcotest.to_alcotest test_a_number_reads_back_as_itself;
          QCheck_alcotest.to_alcotest test_a_double_is_spelt_shortest;
          Alcotest.test_case "every exponent" `Quick every_exponent;
          Alcotest.test_case "known spellings" `Quick spellings_known;
          Alcotest.test_case "longer than the buffer" `Quick
            test_a_value_longer_than_the_buffer;
          Alcotest.test_case "within writing, and on several domains" `Quick
            written_within_writing;
          QCheck_alcotest.to_alcotest texts_checked;
          QCheck_alcotest.to_alcotest any_value_read_back;
        ]
        @ List.map QCheck_alcotest.to_alcotest integers_written
        @ List.map QCheck_alcotest.to_alcotest exact_numbers );
      ( "derived",
        [
          Alcotest.test_case "fields keep their names" `Quick
            derived_fields_keep_their_names;
          Alcotest.test_case "built as the module loads" `Quick derived_built;
          Alcotest.test_case "shared between domains" `Quick derived_shared;
          Alcotest.test_case "values" `Quick derived;
          Alcotest.test_case "unions inside unions" `Quick nested_unions;
          Alcotest.test_case "schema" `Quick derived_schema;
          Alcotest.test_case "options, any JSON and arrays" `Quick
            derived_options;
          Alcotest.test_case "what once did not compile" `Quick derived_awkward;
          Alcotest.test_case "the stdlib's types by their modules' names" `Quick
            derived_qualified;
          Alcotest.test_case "an instant, a duration and a UUID" `Quick
            derived_times;
          Alcotest.test_case "attributes" `Quick derived_attributes;
          Alcotest.test_case "read-only and write-only" `Quick access;
          Alcotest.test_case "OCaml's own deprecation" `Quick derived_deprecated;
        ] );
      ( "kinds",
        [
          Alcotest.test_case "instant" `Quick (kind_rows "instant" J.instant);
          Alcotest.test_case "date" `Quick (kind_rows "date" J.date);
          Alcotest.test_case "duration" `Quick (kind_rows "duration" J.duration);
          Alcotest.test_case "uuid" `Quick (kind_rows "uuid" (J.uuid ()));
          Alcotest.test_case "uuid v7" `Quick
            (kind_rows "uuid v7" (J.uuid ~version:V7 ()));
          Alcotest.test_case "base64" `Quick (kind_rows "base64" J.base64);
          Alcotest.test_case "base64url" `Quick
            (kind_rows "base64url" J.base64url);
          Alcotest.test_case "uri" `Quick (kind_rows "uri" J.uri);
          Alcotest.test_case "ipv4" `Quick (kind_rows "ipv4" J.ipv4);
          Alcotest.test_case "ipv6" `Quick (kind_rows "ipv6" J.ipv6);
          Alcotest.test_case "an internationalised host, by IdnaTestV2" `Quick
            idna_rows;
          Alcotest.test_case "a label longer than DNS allows" `Quick long_label;
          Alcotest.test_case "malformed" `Quick malformed;
          Alcotest.test_case "one's own" `Quick own_kinds;
          Alcotest.test_case "spellings" `Quick spellings;
        ]
        @ List.map QCheck_alcotest.to_alcotest kinds_round_trip );
    ]
