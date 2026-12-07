(* Documents that take each path of the reader -- records, any value, unions
   whose tag comes after the members it decides, a map, numbers, text -- of
   a size where one read takes milliseconds: wiretype alone, measured before
   and after a change to the reader. *)

module J = Wiretype

type colour = Red | Green | Blue [@@deriving wiretype]

type item = {
  sku : string;
  name : string; [@min_length 1] [@max_length 200]
  quantity : int; [@min 0] [@max 1_000_000]
  price : float; [@min 0.]
  in_stock : bool;
  colour : colour;
  tags : string list; [@max_items 16]
  note : string option;
  updated : Ptime.t;
}
[@@deriving wiretype]

type shape =
  | Circle of { radius : float }
  | Rect of { width : float; height : float }
  | Label of { text : string; size : int }
[@@deriving wiretype] [@@tag "kind"]

let colours = [| "red"; "green"; "blue" |]

(* Deterministic documents of a size where one read takes milliseconds, so
   the clock's resolution and a stray pause matter little. *)

let items n =
  let b = Buffer.create (n * 256) in
  Buffer.add_char b '[';
  for i = 0 to n - 1 do
    if i > 0 then Buffer.add_char b ',';
    Printf.bprintf b
      {|{"sku":"SKU-%06d","name":"Item number %d, \"quoted\" and café","quantity":%d,"price":%d.%02d,"in_stock":%b,"colour":"%s","tags":["a%d","b","c"],%s"updated":"2026-%02d-%02dT12:%02d:00.%03dZ"}|}
      i i
      (i * 7 mod 1000)
      (i mod 500) (i mod 100)
      (i mod 2 = 0)
      colours.(i mod 3)
      (i mod 10)
      (if i mod 3 = 0 then {|"note":"a note",|} else {|"note":null,|})
      ((i mod 12) + 1)
      ((i mod 28) + 1)
      (i mod 60) (i mod 1000)
  done;
  Buffer.add_char b ']';
  Buffer.contents b

(* The tag after the members it decides, so the reader takes its slower
   path, remembering what it read before the tag. *)
let shapes n =
  let b = Buffer.create (n * 64) in
  Buffer.add_char b '[';
  for i = 0 to n - 1 do
    if i > 0 then Buffer.add_char b ',';
    match i mod 3 with
    | 0 -> Printf.bprintf b {|{"kind":"circle","radius":%d.5}|} i
    | 1 -> Printf.bprintf b {|{"width":%d.25,"height":2e3,"kind":"rect"}|} i
    | _ -> Printf.bprintf b {|{"text":"label %d","kind":"label","size":%d}|} i i
  done;
  Buffer.add_char b ']';
  Buffer.contents b

let scores n =
  let b = Buffer.create (n * 24) in
  Buffer.add_char b '{';
  for i = 0 to n - 1 do
    if i > 0 then Buffer.add_char b ',';
    Printf.bprintf b {|"player-%d":%d|} i (i * 31 mod 100_000)
  done;
  Buffer.add_char b '}';
  Buffer.contents b

let numbers n =
  let b = Buffer.create (n * 24) in
  Buffer.add_char b '[';
  for i = 0 to n - 1 do
    if i > 0 then Buffer.add_char b ',';
    Printf.bprintf b "%.17g" (Float.of_int i *. 1.000_000_7 /. 3.)
  done;
  Buffer.add_char b ']';
  Buffer.contents b

let texts n =
  let b = Buffer.create (n * 80) in
  Buffer.add_char b '[';
  for i = 0 to n - 1 do
    if i > 0 then Buffer.add_char b ',';
    Printf.bprintf b
      {|"line %d: tab\there, newline\n, emoji 😀, plain text that runs on for a while"|}
      i
  done;
  Buffer.add_char b ']';
  Buffer.contents b

type case = Case : { name : string; text : string; shape : 'a J.t } -> case

let cases =
  [
    Case { name = "records"; text = items 10_000; shape = J.list item_shape };
    Case { name = "records as any"; text = items 10_000; shape = J.Value.shape };
    Case { name = "unions"; text = shapes 30_000; shape = J.list shape_shape };
    Case
      {
        name = "dict";
        text = scores 50_000;
        shape = J.dict ~key:J.string ~value:J.int ();
      };
    Case { name = "numbers"; text = numbers 100_000; shape = J.list J.number };
    Case { name = "strings"; text = texts 20_000; shape = J.list J.string };
  ]
