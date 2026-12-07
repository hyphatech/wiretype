(* The deriver's refusals: a type with no description is refused where it is
   written, saying what to write instead. Each snippet is parsed and expanded
   in-process by the deriver this executable links, which reports a refusal
   as an error in its output. *)

open Ppxlib [@@litany.allow
              "open-of-ordinary-module: every ppxlib rewriter opens Ppxlib to \
               read the AST it matches"]

let contains s sub =
  let n = String.length s and m = String.length sub in
  let rec at i =
    i + m <= n && (String.equal (String.sub s i m) sub || at (i + 1))
  in
  at 0

(* Every error the expansion holds, as its message: each is printed as
   [[%ocaml.error "..."]], its message an OCaml string literal after any
   blanks. *)
let errors expanded =
  let printed = Format.asprintf "%a" Pprintast.structure expanded in
  let marker = "[%ocaml.error" in
  let n = String.length printed and m = String.length marker in
  let rec from i acc =
    if i + m > n then List.rev acc
    else if String.equal (String.sub printed i m) marker then
      let message =
        Scanf.sscanf (String.sub printed (i + m) (n - i - m)) " %S" Fun.id
      in
      from (i + m) (message :: acc)
    else from (i + 1) acc
  in
  from 0 []

let expand source =
  let structure = Parse.implementation (Lexing.from_string source) in
  match Driver.map_structure structure with
  | expanded -> (
      match errors expanded with
      | [] -> Ok (Format.asprintf "%a" Pprintast.structure expanded)
      | ms -> Error (String.concat "\n" ms))
  | exception Location.Error e -> Error (Location.Error.message e)

(* A refusal is an error in the output, at its place. *)
let refused source message () =
  let said = match expand source with Ok out -> out | Error m -> m in
  if not (contains said message) then
    Alcotest.failf "expected %S in:\n%s" message said

(* What a declaration derives, without the declaration itself, so two
   spellings of one type are compared by the description each writes. *)
let derived source =
  let structure = Parse.implementation (Lexing.from_string source) in
  let items =
    List.filter
      (fun (item : structure_item) ->
        match item.pstr_desc with Pstr_type _ -> false | _ -> true)
      (Driver.map_structure structure)
  in
  Format.asprintf "%a" Pprintast.structure items

let accepted source () =
  match expand source with
  | Ok _ -> ()
  | Error m -> Alcotest.failf "refused: %s" m

let () =
  Alcotest.run "ppx_wiretype"
    [
      ( "refusals",
        [
          Alcotest.test_case "a function" `Quick
            (refused "type t = { f : int -> int } [@@deriving wiretype]"
               "this type has no description");
          Alcotest.test_case "a scalar wiretype has no description of" `Quick
            (fun () ->
              List.iter
                (fun (ty, message) ->
                  refused
                    ("type t = { f : " ^ ty ^ " } [@@deriving wiretype]")
                    message ())
                [
                  ("int32", "int32 has no description; write int");
                  ("nativeint", "nativeint has no description; write int64");
                  ("char", "char has no description; write string");
                  ("bytes", "bytes has no description; write string");
                  ("int32 list", "int32 has no description; write int");
                  ("Int32.t", "int32 has no description; write int");
                  ("Nativeint.t", "nativeint has no description; write int64");
                  ("Char.t", "char has no description; write string");
                  ("Bytes.t", "bytes has no description; write string");
                  ("Char.t option", "char has no description; write string");
                  ("Stdlib.Int32.t", "int32 has no description; write int");
                  ( "Stdlib.Nativeint.t",
                    "nativeint has no description; write int64" );
                  ("Stdlib.Char.t", "char has no description; write string");
                  ("Stdlib.Bytes.t", "bytes has no description; write string");
                ]);
          Alcotest.test_case "several arguments" `Quick
            (refused "type t = A of int * string [@@deriving wiretype]"
               "give them names in an inline record");
          Alcotest.test_case "a case that is no object" `Quick
            (refused "type t = A of int | B [@@deriving wiretype]"
               "A's argument is no object, and a case is an object's members; \
                give it a name in an inline record");
          Alcotest.test_case "a case that is a list, an option or a tuple"
            `Quick (fun () ->
              List.iter
                (fun arg ->
                  refused
                    ("type t = A of " ^ arg ^ " [@@deriving wiretype]")
                    "give it a name in an inline record" ())
                [ "int list"; "string option"; "(int * int)"; "unit" ]);
          Alcotest.test_case "an option of an option, by its module's name"
            `Quick
            (refused
               "type t = { a : Int.t Option.t option } [@@deriving wiretype]"
               "an option of an option may be left out");
          Alcotest.test_case "an option of unit, by its module's name" `Quick
            (refused
               "type t = { a : Stdlib.Unit.t option } [@@deriving wiretype]"
               "a unit option may be left out");
          Alcotest.test_case "a case that is a scalar, by its module's name"
            `Quick (fun () ->
              List.iter
                (fun arg ->
                  refused
                    ("type t = A of " ^ arg ^ " [@@deriving wiretype]")
                    "give it a name in an inline record" ())
                [ "String.t"; "Stdlib.Int.t"; "int List.t"; "Stdlib.Unit.t" ]);
          Alcotest.test_case "a case that is a time" `Quick (fun () ->
              List.iter
                (fun arg ->
                  refused
                    ("type t = A of " ^ arg ^ " [@@deriving wiretype]")
                    "give it a name in an inline record" ())
                [ "Ptime.t"; "Mtime.Span.t"; "Mtime.span" ]);
          Alcotest.test_case "a case that is a UUID or an array" `Quick
            (fun () ->
              List.iter
                (fun arg ->
                  refused
                    ("type t = A of " ^ arg ^ " [@@deriving wiretype]")
                    "give it a name in an inline record" ())
                [ "Uuidm.t"; "int array"; "string Array.t" ]);
          Alcotest.test_case "a polymorphic tag that is no object" `Quick
            (refused "type t = [ `A of string | `B ] [@@deriving wiretype]"
               "`A's argument is no object, and a case is an object's members; \
                give it a record type of its own");
          Alcotest.test_case "bounds nothing is between" `Quick
            (refused
               "type t = { n : int [@min 5] [@max 3] } [@@deriving wiretype]"
               "wiretype: [@min 5] and [@max 3] leave no value between them");
          Alcotest.test_case "a length's, a count's, an exclusive one's" `Quick
            (fun () ->
              List.iter
                (fun field ->
                  refused
                    ("type t = { " ^ field ^ " } [@@deriving wiretype]")
                    "leave no value between them" ())
                [
                  "s : string [@min_length 3] [@max_length 2]";
                  "l : int list [@min_items 1] [@max_items 0]";
                  "m : (string * int) list [@dict] [@min_properties 9] \
                   [@max_properties 1]";
                  "x : float [@above 1.] [@below 1.]";
                  "x : float [@min 1.5] [@below 1.5]";
                  "x : float [@above 2.] [@max 1e0]";
                  "n : int64 [@min 2L] [@max 1L]";
                ]);
          Alcotest.test_case "a bound on text" `Quick
            (refused "type t = { n : string [@min 1] } [@@deriving wiretype]"
               "bound an int, an int64 or a float");
          Alcotest.test_case "a length on a number" `Quick
            (refused
               "type t = { n : int [@max_length 1] } [@@deriving wiretype]"
               "[@max_length] bound a string");
          Alcotest.test_case "an unknown spelling" `Quick
            (refused
               "type t = { a : int } [@@rename_all pascal] [@@deriving \
                wiretype]"
               "[@@rename_all pascal]: write camel, kebab or snake");
          Alcotest.test_case "an abstract type" `Quick
            (refused "type t [@@deriving wiretype]" "is abstract");
          Alcotest.test_case "a map that is not a list of pairs" `Quick
            (refused "type t = { m : int list [@dict] } [@@deriving wiretype]"
               "[@dict] describes a (key * value) list");
          Alcotest.test_case "a map's bound on a list" `Quick
            (refused
               "type t = { m : int list [@min_properties 1] } [@@deriving \
                wiretype]"
               "[@min_properties] and [@max_properties] bound a map");
          Alcotest.test_case "an item bound on a map" `Quick
            (refused
               "type t = { m : (string * int) list [@dict] [@min_items 1] } \
                [@@deriving wiretype]"
               "a map is bounded by [@min_properties]");
          Alcotest.test_case "a member named twice" `Quick
            (refused
               "type t = { a : int; b : int [@key \"a\"] } [@@deriving \
                wiretype]"
               "a and b are both the member \"a\"");
          Alcotest.test_case "a member spelt twice" `Quick
            (refused
               "type t = { a_b : int; aB : int } [@@rename_all camel] \
                [@@deriving wiretype]"
               "a_b and aB are both the member \"aB\"");
          Alcotest.test_case "an option of an option" `Quick
            (refused "type t = { a : int option option } [@@deriving wiretype]"
               "Some None would be written as null and read back as None");
          Alcotest.test_case "an option of an option, with a default" `Quick
            (refused
               "type t = { a : int option option [@default None] } [@@deriving \
                wiretype]"
               "Some None would be written as null and read back as None");
          Alcotest.test_case "an option of an option, wherever it is" `Quick
            (fun () ->
              List.iter
                (fun source ->
                  refused source
                    "None and Some None would both be written as null; tell \
                     them apart with a variant"
                    ())
                [
                  "type t = int option option [@@deriving wiretype]";
                  "type t = { a : int option option list } [@@deriving \
                   wiretype]";
                  "type t = { a : (string * int option option) list [@dict] } \
                   [@@deriving wiretype]";
                  "type t = int option option * int [@@deriving wiretype]";
                  "type t = A of { a : int option option list } [@@deriving \
                   wiretype]";
                  "type t = { a : t option option list } [@@deriving wiretype]";
                ]);
          Alcotest.test_case "an option of unit" `Quick (fun () ->
              refused "type t = { a : unit option } [@@deriving wiretype]"
                "Some () would be written as null and read back as None; write \
                 a bool"
                ();
              refused "type t = unit option list [@@deriving wiretype]"
                "None and Some () would both be written as null; write a bool"
                ());
          Alcotest.test_case "a member that is the tag" `Quick
            (refused
               "type t = A of { type_ : string } | B [@@deriving wiretype]"
               "type_ is the member \"type\", which is the union's tag");
          Alcotest.test_case "every refusal in a file, and the rest derived"
            `Quick (fun () ->
              let source =
                "type a = { f : int -> int } [@@deriving wiretype]\n\
                 type b = { g : string [@min 1]; h : int [@max_length 2] } \
                 [@@deriving wiretype]\n\
                 type c = { i : int } [@@deriving wiretype]"
              in
              let structure =
                Driver.map_structure
                  (Parse.implementation (Lexing.from_string source))
              in
              Alcotest.(check int)
                "three refusals" 3
                (List.length (errors structure));
              Alcotest.(check bool)
                "c is still derived" true
                (contains
                   (Format.asprintf "%a" Pprintast.structure structure)
                   "let c_shape"));
          Alcotest.test_case "read-only and write-only at once" `Quick
            (refused
               "type t = { a : int; [@read_only] [@write_only] } [@@deriving \
                wiretype]"
               "write [@read_only] or [@write_only], not both");
          Alcotest.test_case "read-only, with nothing to be read as" `Quick
            (refused "type t = { id : int; [@read_only] } [@@deriving wiretype]"
               "id is read-only, so a request's is never read; give it \
                [@default e] to be read as, or make it an option");
          Alcotest.test_case "read-only, with a default or as an option" `Quick
            (accepted
               "type t = { id : int; [@read_only] [@default 0] b : int option \
                [@read_only] } [@@deriving wiretype]");
          Alcotest.test_case "two constructors written alike" `Quick
            (refused "type t = A | B [@name \"a\"] [@@deriving wiretype]"
               "two constructors are written \"a\"");
          Alcotest.test_case "an exclusive bound on an int" `Quick
            (refused "type t = { a : int [@above 0] } [@@deriving wiretype]"
               "[@above] and [@below] bound a float; on an int, write [@min] \
                or [@max]");
          Alcotest.test_case "an abstract type, and what to write" `Quick
            (refused "type t [@@deriving wiretype]"
               "write its description by hand, as shape");
          Alcotest.test_case "an extensible type, and what to write" `Quick
            (refused "type t = .. [@@deriving wiretype]"
               "write its description by hand, as shape");
          Alcotest.test_case "a map that is none, and what to write" `Quick
            (refused "type t = { m : int list [@dict] } [@@deriving wiretype]"
               "drop [@dict], or describe it with [@with d]");
          Alcotest.test_case
            "a bound on what it cannot bound, and what to write" `Quick
            (refused "type t = { n : string [@min 1] } [@@deriving wiretype]"
               "drop them, or describe it with [@with d]");
          Alcotest.test_case "an attribute wiretype has not" `Quick
            (refused
               "type t = { a : int [@wiretype.mni 1] } [@@deriving wiretype]"
               "[@wiretype.mni] is no attribute of wiretype's");
          Alcotest.test_case "an attribute where wiretype does not read it"
            `Quick
            (refused "type t = A [@key \"x\"] | B [@@deriving wiretype]"
               "[@key] is read on a record's field, not here");
          Alcotest.test_case "a tag on a type that is no union" `Quick
            (refused "type t = { a : int } [@@tag \"k\"] [@@deriving wiretype]"
               "[@@tag] names a union's tag, and t is no union");
          Alcotest.test_case "an inherited polymorphic variant" `Quick
            (refused "type a = [ `A ] type t = [ a | `B ] [@@deriving wiretype]"
               "list its tags");
          Alcotest.test_case "a polymorphic tag with several types" `Quick
            (refused "type t = [ `A of int & string ] [@@deriving wiretype]"
               "has several types");
          Alcotest.test_case "an unnamed parameter" `Quick
            (refused "type _ t = { a : int } [@@deriving wiretype]"
               "a type parameter is named");
          Alcotest.test_case "a bound beside [@with d]" `Quick
            (refused
               "type t = { a : int [@with d] [@min 1] } [@@deriving wiretype]"
               "is bounded by d");
          Alcotest.test_case "an item bound on what is no list" `Quick
            (refused "type t = { a : int [@min_items 1] } [@@deriving wiretype]"
               "[@min_items] and [@max_items] bound a list");
          Alcotest.test_case "two polymorphic tags written alike" `Quick
            (refused "type t = [ `A | `B [@name \"a\"] ] [@@deriving wiretype]"
               "two constructors are written \"a\"");
        ] );
      ( "accepted",
        [
          Alcotest.test_case "a signature" `Quick (fun () ->
              let signature =
                Driver.map_signature
                  (Parse.interface
                     (Lexing.from_string
                        "type 'a t = { a : 'a } [@@deriving wiretype]\n\
                         type u = A | B [@@deriving wiretype]"))
              in
              let printed =
                Format.asprintf "%a" Pprintast.signature signature
              in
              List.iter
                (fun sub ->
                  Alcotest.(check bool) sub true (contains printed sub))
                [
                  "val shape : 'a Wiretype.t -> 'a t Wiretype.t";
                  "val u_shape : u Wiretype.t";
                ]);
          Alcotest.test_case "a case whose argument is a named type" `Quick
            (accepted
               "type 'a t = A of point | B of M.t | C of 'a [@@deriving \
                wiretype]");
          Alcotest.test_case "bounds one value meets, or not literals" `Quick
            (accepted
               "type t = { a : int [@min 3] [@max 3]; b : float [@min 1.] \
                [@max 1.]; c : int [@min n] [@max 0] } [@@deriving wiretype]");
          Alcotest.test_case "a tuple" `Quick
            (accepted
               "type t = { p : int * string * float } [@@deriving wiretype]");
          Alcotest.test_case "a map, on its field and on its type" `Quick
            (accepted
               "type t = { a : (string * int) list [@dict] [@max_properties \
                3]; b : ((string * int) list[@dict]) option } [@@deriving \
                wiretype]");
          Alcotest.test_case "an option that is read-only, with examples" `Quick
            (accepted
               "type t = { a : string option; [@read_only] [@examples [ \"x\" \
                ]] } [@@deriving wiretype]");
          Alcotest.test_case "an option of a list of options" `Quick
            (accepted
               "type t = { a : int option list option; b : int option list } \
                [@@deriving wiretype]");
          Alcotest.test_case "a deprecated member" `Quick
            (accepted
               "type t = { a : int; [@wiretype.deprecated] b : int } \
                [@@deriving wiretype]");
          Alcotest.test_case "OCaml's own deprecation, with a payload" `Quick
            (accepted
               "type t = { a : int; [@deprecated \"use b\"] b : int } \
                [@@deriving wiretype]");
          Alcotest.test_case "OCaml's own deprecation is not a document's"
            `Quick (fun () ->
              List.iter
                (fun attribute ->
                  let said =
                    derived
                      ("type t = { a : int " ^ attribute
                     ^ " } [@@deriving wiretype]")
                  in
                  Alcotest.(check bool)
                    attribute false
                    (contains said "~deprecated:true"))
                [ "[@deprecated]"; "[@ocaml.deprecated]" ]);
          Alcotest.test_case "a stdlib type by its module's name" `Quick
            (fun () ->
              List.iter
                (fun (qualified, short) ->
                  let record ty =
                    "type t = { f : " ^ ty ^ " } [@@deriving wiretype]"
                  in
                  Alcotest.(check string)
                    qualified
                    (derived (record short))
                    (derived (record qualified)))
                [
                  ("Int.t", "int");
                  ("Int64.t", "int64");
                  ("Float.t", "float");
                  ("String.t", "string");
                  ("Bool.t", "bool");
                  ("Unit.t", "unit");
                  ("Int.t List.t", "int list");
                  ("Int.t Array.t", "int array");
                  ("String.t Option.t", "string option");
                  ("Stdlib.Int.t", "int");
                  ("Stdlib.Int64.t", "int64");
                  ("Stdlib.Float.t", "float");
                  ("Stdlib.String.t", "string");
                  ("Stdlib.Bool.t", "bool");
                  ("Stdlib.Unit.t", "unit");
                  ("Stdlib.Int.t Stdlib.List.t", "int list");
                  ("Stdlib.Int.t Stdlib.Array.t", "int array");
                  ("Stdlib.String.t Stdlib.Option.t", "string option");
                  ("Int.t [@min 1] [@max 9]", "int [@min 1] [@max 9]");
                  ("Int64.t [@min 1L]", "int64 [@min 1L]");
                  ("Float.t [@above 0.]", "float [@above 0.]");
                  ("String.t [@min_length 1]", "string [@min_length 1]");
                  ("Int.t List.t [@max_items 3]", "int list [@max_items 3]");
                  ( "(String.t * Int.t) List.t [@dict]",
                    "(string * int) list [@dict]" );
                  ( "String.t Option.t [@default \"a\"]",
                    "string option [@default \"a\"]" );
                ]);
          Alcotest.test_case "a UUID" `Quick (fun () ->
              Alcotest.(check bool)
                "Uuidm.t" true
                (contains
                   (derived "type t = { id : Uuidm.t } [@@deriving wiretype]")
                   "Wiretype.uuid ()"));
          Alcotest.test_case "a type of a module of another name" `Quick
            (fun () ->
              let said =
                derived
                  "type t = { a : M.t; b : String.u; c : Stdlib.Seq.t } \
                   [@@deriving wiretype]"
              in
              List.iter
                (fun sub -> Alcotest.(check bool) sub true (contains said sub))
                [ "M.shape"; "String.u_shape"; "Stdlib.Seq.shape" ]);
          Alcotest.test_case "another deriver's attributes" `Quick
            (accepted
               "type t = { a : int [@yojson.key \"b\"] [@ocaml.warning \
                \"-32\"] } [@@deriving wiretype]");
        ] );
    ]
