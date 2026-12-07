(* The documents measured, each a type derived for wiretype and for yojson,
   as a user derives them, and a value of it made from a fixed seed, so
   every run reads and writes the same bytes. Their shapes are those of the
   files JSON readers are commonly measured on: an API's answer, a timeline
   of posts (twitter.json), a map's polygons (canada.json) and a catalogue
   of ids (citm_catalog.json); and for TOML, a package's manifest. *)

module J = Wiretype

(* The converters ppx_yojson_conv's code calls by name, which its
   documentation brings in by opening Primitives. *)
module Y = Ppx_yojson_conv_lib.Yojson_conv.Primitives

let int_of_yojson = Y.int_of_yojson
let yojson_of_int = Y.yojson_of_int
let string_of_yojson = Y.string_of_yojson
let yojson_of_string = Y.yojson_of_string
let bool_of_yojson = Y.bool_of_yojson
let yojson_of_bool = Y.yojson_of_bool
let float_of_yojson = Y.float_of_yojson
let yojson_of_float = Y.yojson_of_float
let list_of_yojson = Y.list_of_yojson
let yojson_of_list = Y.yojson_of_list
let option_of_yojson = Y.option_of_yojson
let yojson_of_option = Y.yojson_of_option

(* HttpArena's json test: a list of records of nine members. *)

type rating = { score : int; count : int } [@@deriving wiretype, yojson]

type priced = {
  id : int;
  name : string;
  category : string;
  price : int;
  quantity : int;
  active : bool;
  tags : string list;
  rating : rating;
  total : int;
}
[@@deriving wiretype, yojson]

type answer = { items : priced list; count : int } [@@deriving wiretype, yojson]

let names = [| "Alpha Widget"; "Pro Valve"; "Core Relay"; "Ultra Sensor" |]
let categories = [| "electronics"; "tools"; "home"; "garden" |]
let tags = [| "sale"; "heavy-duty"; "popular"; "fast"; "new"; "wireless" |]

let answer n =
  let priced i =
    let price = 100 + (i * 37 mod 900) and quantity = 1 + (i * 13 mod 99) in
    {
      id = i;
      name = names.(i mod 4);
      category = categories.(i mod 4);
      price;
      quantity;
      active = i mod 3 <> 0;
      tags = List.init (3 + (i mod 2)) (fun k -> tags.((i + k) mod 6));
      rating = { score = i * 7 mod 50; count = i * 29 mod 300 };
      total = price * quantity * 2;
    }
  in
  { items = List.init n priced; count = n }

(* A timeline of posts: text in many scripts with escapes, a nested author,
   members left out, and ids of sixteen digits -- below 2^53, since jsont
   writes a larger integer as a string. *)

type user = {
  id : int;
  screen_name : string;
  name : string;
  description : string;
  followers_count : int;
  verified : bool;
  url : string option; [@yojson.option]
}
[@@deriving wiretype, yojson]

type hashtag = { text : string; indices : int list }
[@@deriving wiretype, yojson]

type status = {
  id : int;
  created_at : string;
  text : string;
  user : user;
  hashtags : hashtag list;
  retweet_count : int;
  favorited : bool;
  in_reply_to_status_id : int option; [@yojson.option]
  lang : string;
}
[@@deriving wiretype, yojson]

type timeline = { statuses : status list; count : int }
[@@deriving wiretype, yojson]

let phrases =
  [|
    "Plain words, as most posts are.";
    "日本語のテキストと、句読点。";
    "Ce café est très bon, merci !";
    "Emoji 😀🎉 and a \"quoted\" word.";
    "A line\nand a tab\there, a back\\slash and a /slash.";
    "Ελληνικά και Русский текст.";
  |]

let timeline n =
  let state = Random.State.make [| 7 |] in
  let status i =
    let user =
      {
        id = 1_000_000_000_000 + Random.State.int state 1_000_000;
        screen_name = Printf.sprintf "user_%d" (i mod 97);
        name = phrases.(i mod 6);
        description = phrases.((i + 2) mod 6) ^ " " ^ phrases.((i + 3) mod 6);
        followers_count = Random.State.int state 100_000;
        verified = i mod 11 = 0;
        url =
          (if i mod 3 = 0 then None
           else Some (Printf.sprintf "https://example.com/u/%d" i));
      }
    in
    {
      id = 1_407_000_000_000_000 + i;
      created_at =
        Printf.sprintf "Sun Aug 31 %02d:%02d:%02d +0000 2014" (i mod 24)
          (i mod 60)
          (i * 7 mod 60);
      text = phrases.(i mod 6) ^ " " ^ phrases.((i + 1) mod 6);
      user;
      hashtags =
        List.init (i mod 4) (fun k ->
            { text = tags.((i + k) mod 6); indices = [ k * 10; (k * 10) + 6 ] });
      retweet_count = Random.State.int state 5_000;
      favorited = i mod 5 = 0;
      in_reply_to_status_id =
        (if i mod 4 = 0 then Some (1_406_000_000_000_000 + i) else None);
      lang = (match i mod 3 with 0 -> "en" | 1 -> "ja" | _ -> "fr");
    }
  in
  { statuses = List.init n status; count = n }

(* A map's polygons: most of the document is numbers of seventeen digits. *)

type geometry = {
  type_ : string; [@key "type"]
  coordinates : float list list list;
}
[@@deriving wiretype, yojson]

type properties = { name : string } [@@deriving wiretype, yojson]

type feature = {
  type_ : string; [@key "type"]
  properties : properties;
  geometry : geometry;
}
[@@deriving wiretype, yojson]

type geo = { type_ : string; [@key "type"] features : feature list }
[@@deriving wiretype, yojson]

let geo ~features ~points =
  let state = Random.State.make [| 11 |] in
  let ring () =
    List.init points (fun _ ->
        [
          -141. +. Random.State.float state 90.;
          41. +. Random.State.float state 42.;
        ])
  in
  let feature i =
    {
      type_ = "Feature";
      properties = { name = Printf.sprintf "region %d" i };
      geometry = { type_ = "Polygon"; coordinates = [ ring (); ring () ] };
    }
  in
  { type_ = "FeatureCollection"; features = List.init features feature }

(* A catalogue: maps of ids to names, and records of short members, read as
   a tree alone. *)

let catalogue n =
  let id i = Printf.sprintf "%d" (138_586_341 + i) in
  let value_of_int i = J.Value.Int (Int64.of_int i) in
  let name i = J.Value.String (Printf.sprintf "Event %d" i) in
  J.Value.Object
    [
      ( "areaNames",
        J.Value.Object
          (List.init 50 (fun i -> (id i, J.Value.String "Area name"))) );
      ( "events",
        J.Value.Object
          (List.init n (fun i ->
               ( id i,
                 J.Value.Object
                   [
                     ("description", J.Value.Null);
                     ("id", value_of_int (138_586_341 + i));
                     ("logo", J.Value.Null);
                     ("name", name i);
                     ( "subTopicIds",
                       J.Value.Array
                         (List.init 3 (fun k -> value_of_int (337_184_262 + k)))
                     );
                     ("subjectCode", J.Value.Null);
                     ("subtitle", J.Value.Null);
                     ( "topicIds",
                       J.Value.Array
                         (List.init 2 (fun k -> value_of_int (324_846_098 + k)))
                     );
                   ] ))) );
      ( "performances",
        J.Value.Array
          (List.init n (fun i ->
               J.Value.Object
                 [
                   ("eventId", value_of_int (138_586_341 + i));
                   ("id", value_of_int (339_887_544 + i));
                   ("logo", J.Value.Null);
                   ("name", J.Value.Null);
                   ( "prices",
                     J.Value.Array
                       (List.init 4 (fun k ->
                            J.Value.Object
                              [
                                ("amount", value_of_int (90_250 + (k * 1000)));
                                ( "audienceSubCategoryId",
                                  value_of_int 337_100_890 );
                                ( "seatCategoryId",
                                  value_of_int (338_937_295 + k) );
                              ])) );
                   ("start", value_of_int (1_372_701_600_000 + (i * 86_400_000)));
                   ("venueCode", J.Value.String "PLEYEL_PLEYEL");
                 ])) );
    ]

(* A package's manifest: tables, maps of tables, and an array of tables. *)

type package = {
  name : string;
  version : string;
  edition : string;
  authors : string list;
  description : string;
  license : string;
  repository : string;
}
[@@deriving wiretype]

type dependency = {
  version : string;
  features : string list option;
  optional : bool option;
}
[@@deriving wiretype]

type target = { name : string; path : string } [@@deriving wiretype]

type manifest = {
  package : package;
  dependencies : (string * dependency) list; [@dict]
  dev_dependencies : (string * dependency) list;
      [@dict] [@key "dev-dependencies"]
  bin : target list;
  features : (string * string list) list; [@dict]
}
[@@deriving wiretype]

let manifest ~dependencies =
  let dependency i =
    ( Printf.sprintf "crate-%03d" i,
      {
        version = Printf.sprintf "%d.%d" (i mod 4) (i mod 10);
        features =
          (if i mod 3 = 0 then Some [ "std"; Printf.sprintf "feature-%d" i ]
           else None);
        optional = (if i mod 5 = 0 then Some true else None);
      } )
  in
  {
    package =
      {
        name = "measured";
        version = "0.8.0";
        edition = "2021";
        authors = [ "A. Person <a.person@example.com>" ];
        description = "A package whose manifest is read and written.";
        license = "MIT";
        repository = "https://example.com/measured";
      };
    dependencies = List.init dependencies dependency;
    dev_dependencies =
      List.init (dependencies / 4) (fun i -> dependency (dependencies + i));
    bin =
      List.init 3 (fun i ->
          {
            name = Printf.sprintf "tool-%d" i;
            path = Printf.sprintf "src/bin/tool_%d.rs" i;
          });
    features =
      [
        ("default", [ "std" ]);
        ("std", []);
        ("full", List.init 8 (fun i -> Printf.sprintf "crate-%03d/std" i));
      ];
  }
