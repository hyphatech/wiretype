(* Writing a value by its description, minified. A value that cannot be
   written -- by a description made to read only, by a kind it is outside, or
   as a document no reader would take: text that is not UTF-8, a member given
   twice, nesting past what the reader reads -- stops the writing at its
   place, and is handed to the caller, never raised past this module. *)

module S = Shape
module P = Problem
module U = Unwritable

let max_depth = 512

exception Stop of U.t

type path = P.segment list (* innermost first *)

let fail (path : path) code fmt =
  Printf.ksprintf
    (fun message -> raise (Stop { U.at = List.rev path; code; message }))
    fmt

(* The one union an object may have, found where it was declared. *)
type 'o packed = Packed : ('o, 'c) S.cases -> 'o packed

let rec find_cases : type o f. (o, f) S.fields -> o packed option = function
  | S.Build _ | S.Unread -> None
  | S.Mem (prev, _) -> find_cases prev
  | S.Cases (prev, c) -> (
      match find_cases prev with Some p -> Some p | None -> Some (Packed c))

(* RFC 8259 §8.1: a document is UTF-8. *)
let not_utf8 path = fail path U.Not_utf8 "%s" Sentence.text_not_utf8
let text b path s = if not (Writing.utf_8 b s) then not_utf8 path

let enter path depth =
  if depth >= max_depth then
    let path, message = Sentence.too_deep ~max_depth path in
    fail path U.Too_deep "%s" message

(* A bound broken is refused in the words a reader says it in, the first
   the description states. *)
let within path = function
  | [] -> ()
  | (_, message) :: _ -> fail path U.Out_of_bounds "%s" message

let named (about : S.about) =
  if String.equal about.kind "" then "value" else about.kind

(* What a writer refuses, each in one place, so a value is refused with the
   same code whatever format it is written in. *)
let not_a_word path w = fail path U.Unspellable "%s" (Sentence.not_a_word w)

let name_not_text path n =
  fail path U.Name_not_text "%s" (Sentence.name_not_text n)

let name_twice path n = fail path U.Repeated_member "%s" (Sentence.name_twice n)
let null_as_none path = fail path U.Unspellable "%s" Sentence.null_as_none

let never_written path about =
  fail path U.Read_only "%s" (Sentence.read_never_written (named about))

let member_never_written path =
  fail path U.Read_only "%s" Sentence.member_read_never_written

let not_its_union path = fail path U.Unspellable "%s" Sentence.not_its_union
let unspellable path message = fail path U.Unspellable "%s" message
let only_itself path = fail path U.Unspellable "%s" Sentence.writes_nothing

let member_twice path =
  fail path U.Repeated_member "%s" Sentence.repeated_member

(* No description written by hand or derived goes through so many before
   it reads or writes a value: only one that goes round them for ever. *)
let max_selves = 512

let rec value : type a. Buffer.t -> path -> int -> a S.t -> a -> unit =
 fun b path depth shape v -> described b path depth 0 shape v

(* [selves] is how many descriptions of themselves have been gone through
   since a value was last begun, as the reader counts them. *)
and described : type a. Buffer.t -> path -> int -> int -> a S.t -> a -> unit =
 fun b path depth selves shape v ->
  match shape with
  | S.Null _ -> Buffer.add_string b "null"
  | S.Bool -> Buffer.add_string b (if v then "true" else "false")
  | S.Int bounds ->
      within path (Bounds.int bounds v);
      Writing.int b v
  | S.Int64 bounds ->
      within path (Bounds.int64 bounds v);
      Writing.int64 b v
  | S.Number bounds ->
      if not (Float.is_finite v) then
        fail path U.Unspellable "%s is no JSON number." (Float.to_string v);
      within path (Bounds.number bounds v);
      Text.number b v
  | S.String length ->
      within path (Bounds.length length v);
      text b path v
  | S.Enum (_, e) ->
      let w = e.word v in
      if List.exists (fun (w', _) -> String.equal w w') e.words then
        text b path w
      else not_a_word path w
  | S.List l ->
      enter path depth;
      (match (l.min_items, l.max_items) with
      | None, None -> ()
      | min, max -> within path (Bounds.items ~min ~max (List.length v)));
      Buffer.add_char b '[';
      List.iteri
        (fun i x ->
          if i > 0 then Buffer.add_char b ',';
          value b (P.Index i :: path) (depth + 1) l.elt x)
        v;
      Buffer.add_char b ']'
  | S.Tuple items ->
      enter path depth;
      Buffer.add_char b '[';
      ignore (parts b path depth items v : int);
      Buffer.add_char b ']'
  | S.Dict d ->
      enter path depth;
      (match (d.min_properties, d.max_properties) with
      | None, None -> ()
      | min, max -> within path (Bounds.members ~min ~max (List.length v)));
      (* An entry is said by its place in the list: its name is what could
         not be written, or written twice. *)
      let names = Hashtbl.create 8 and name = Buffer.create 16 in
      Buffer.add_char b '{';
      List.iteri
        (fun i (k, x) ->
          let at = P.Index i :: path in
          Buffer.clear name;
          value name at depth d.key k;
          let n = Buffer.contents name in
          if not (String.length n > 0 && Char.equal n.[0] '"') then
            name_not_text at n;
          if Hashtbl.mem names n then name_twice at n;
          Hashtbl.add names n ();
          if i > 0 then Buffer.add_char b ',';
          Buffer.add_string b n;
          Buffer.add_char b ':';
          value b at (depth + 1) d.value x)
        v;
      Buffer.add_char b '}'
  | S.Nullable t -> (
      match v with
      | None -> Buffer.add_string b "null"
      | Some x ->
          (* A description that writes null for a value of its own -- one of
             itself, which could not be looked into where it was built --
             would have the value read back as None. *)
          let start = Buffer.length b in
          described b path depth selves t x;
          if
            Buffer.length b - start = 4
            && String.equal (Buffer.sub b start 4) "null"
          then null_as_none path)
  | S.Object (_, o) ->
      enter path depth;
      Buffer.add_char b '{';
      ignore (members b path depth o v true : bool);
      Buffer.add_char b '}'
  | S.Any (about, a) -> (
      match a.pick with
      | Some f -> described b path depth selves (f v) v
      | None -> never_written path about)
  | S.Map (about, m) -> (
      match m.print with
      | None -> never_written path about
      | Some f -> (
          match f v with
          | Ok x -> described b path depth selves m.inner x
          | Error e -> unspellable path e))
  | S.Value -> json b path depth v
  | S.Rec l ->
      if selves >= max_selves then only_itself path
      else described b path depth (selves + 1) (Itself.force l) v

(* Any JSON, held to what a reader takes as any description is. *)
and json b path depth (v : Value.t) =
  match v with
  | Number f when not (Float.is_finite f) ->
      fail path U.Unspellable "%s is no JSON number." (Float.to_string f)
  | Null | Bool _ | Int _ | Number _ | Date_time _ | Date _ | Time _ ->
      Value.write b v
  | String s -> text b path s
  | Array items ->
      enter path depth;
      Buffer.add_char b '[';
      List.iteri
        (fun i x ->
          if i > 0 then Buffer.add_char b ',';
          json b (P.Index i :: path) (depth + 1) x)
        items;
      Buffer.add_char b ']'
  | Object members ->
      enter path depth;
      let names = Hashtbl.create 8 in
      Buffer.add_char b '{';
      List.iteri
        (fun i (name, x) ->
          let at = P.Member name :: path in
          if Hashtbl.mem names name then member_twice at;
          Hashtbl.add names name ();
          if i > 0 then Buffer.add_char b ',';
          text b at name;
          Buffer.add_char b ':';
          json b at (depth + 1) x)
        members;
      Buffer.add_char b '}'

(* The items, each at its index; how many there are so far. *)
and parts : type t f. Buffer.t -> path -> int -> (t, f) S.items -> t -> int =
 fun b path depth items v ->
  match items with
  | S.Items _ -> 0
  | S.Item (prev, it) ->
      let i = parts b path depth prev v in
      if i > 0 then Buffer.add_char b ',';
      value b (P.Index i :: path) (depth + 1) it.described (it.part v);
      i + 1

(* The members, after [first] says whether any has been written: a union's
   tag first, then the object's own, then the case's, as a reader expects
   the tag before what it decides. *)
and members : type o. Buffer.t -> path -> int -> o S.obj -> o -> bool -> bool =
 fun b path depth o v first ->
  match find_cases o.fields with
  | None -> base b path depth o.fields v first
  | Some (Packed (S.Tagged t)) ->
      let c =
        match t.enc with
        | Some f -> f v
        | None -> member_never_written (P.Member t.name :: path)
      in
      let (S.Case_value (cm, k)) = t.enc_case c in
      if not (listed t.shape t.cases cm) then
        not_its_union (P.Member t.name :: path);
      let omitted = match t.omit with Some f -> f cm.tag | None -> false in
      let first =
        if omitted then first
        else member b path depth first t.name t.shape cm.tag
      in
      let first = base b path depth o.fields v first in
      members b path depth cm.obj k first

(* Whether a case is one of its union's, as a reader reads what is written
   of it: a case listed over the same object, by identity, whose tag is
   written alike. The case itself has the very tag, so only a case not
   listed, or another made alike, writes tags to compare them. *)
and listed : type c k tag.
    tag S.t -> (c, tag) S.case list -> (c, k, tag) S.case_map -> bool =
 fun shape cases cm ->
  let text tag =
    let b = Buffer.create 16 in
    match value b [] 0 shape tag with
    | () -> Some (Buffer.contents b)
    | exception Stop _ -> None
  in
  List.exists
    (fun (S.Case c) -> c.case_about == cm.case_about && c.tag == cm.tag)
    cases
  ||
  match text cm.tag with
  | None -> false
  | Some written ->
      List.exists
        (fun (S.Case c) ->
          c.case_about == cm.case_about
          &&
          match text c.tag with
          | Some t -> String.equal t written
          | None -> false)
        cases

and base : type o f.
    Buffer.t -> path -> int -> (o, f) S.fields -> o -> bool -> bool =
 fun b path depth fields v first ->
  match fields with
  | S.Build _ | S.Unread -> first
  | S.Cases (prev, _) -> base b path depth prev v first
  | S.Mem (prev, m) -> (
      let first = base b path depth prev v first in
      match (m.access, m.get) with
      (* A write-only member is a request's alone: a password. *)
      | S.Write_only, _ -> first
      | (S.Read_write | S.Read_only), None ->
          member_never_written (P.Member m.name :: path)
      | (S.Read_write | S.Read_only), Some enc ->
          let x = enc v in
          let omitted = match m.omit with Some f -> f x | None -> false in
          if omitted then first else member b path depth first m.name m.shape x)

and member : type a.
    Buffer.t -> path -> int -> bool -> string -> a S.t -> a -> bool =
 fun b path depth first name shape x ->
  let at = P.Member name :: path in
  if not first then Buffer.add_char b ',';
  text b at name;
  Buffer.add_char b ':';
  value b at (depth + 1) shape x;
  false

(* The minified text laid out again, a member or an item a line: it is JSON
   this module wrote, so a quote opens and closes text, a backslash inside
   text escapes the next byte, and an empty list or object is its two
   brackets side by side. *)
let indented ~indent s =
  let b = Buffer.create (String.length s * 2) in
  let len = String.length s in
  let line depth =
    Buffer.add_char b '\n';
    Buffer.add_string b (String.make (depth * indent) ' ')
  in
  let rec go i depth ~in_text =
    if i < len then
      let c = String.unsafe_get s i in
      if in_text then (
        Buffer.add_char b c;
        match c with
        | '\\' ->
            Buffer.add_char b (String.unsafe_get s (i + 1));
            go (i + 2) depth ~in_text
        | '"' -> go (i + 1) depth ~in_text:false
        | _ -> go (i + 1) depth ~in_text)
      else
        match c with
        | '"' ->
            Buffer.add_char b c;
            go (i + 1) depth ~in_text:true
        | ('[' | '{') as opening ->
            Buffer.add_char b opening;
            let closing = if Char.equal opening '[' then ']' else '}' in
            if i + 1 < len && Char.equal (String.unsafe_get s (i + 1)) closing
            then (
              Buffer.add_char b closing;
              go (i + 2) depth ~in_text)
            else (
              line (depth + 1);
              go (i + 1) (depth + 1) ~in_text)
        | ']' | '}' ->
            line (depth - 1);
            Buffer.add_char b c;
            go (i + 1) (depth - 1) ~in_text
        | ',' ->
            Buffer.add_char b ',';
            line depth;
            go (i + 1) depth ~in_text
        | ':' ->
            Buffer.add_string b ": ";
            go (i + 1) depth ~in_text
        | _ ->
            Buffer.add_char b c;
            go (i + 1) depth ~in_text
  in
  go 0 0 ~in_text:false;
  Buffer.contents b

(* A domain writes each document into the buffer it wrote its last in, so a
   buffer grows to a document's size once, not on every write: a buffer past
   2 KB is made on the major heap, and so is each it grows to. One written
   while another is -- by a print function writing JSON of its own, or a
   fiber that waits inside one -- finds the spare taken and makes its own.
   A document past [kept] bytes is written in a buffer let go after it, as
   growing to it costs little beside writing it, and a domain holds no more
   than that between writes. A new buffer is 1024 bytes, 128 words, under the
   256 a block may have and still be made on the minor heap. *)
let kept = 65_536
let spare : Buffer.t option Domain.DLS.key = Domain.DLS.new_key (fun () -> None)

let buffered write =
  let b =
    match Domain.DLS.get spare with
    | Some b ->
        Domain.DLS.set spare None;
        b
    | None -> Buffer.create 1024
  in
  let written = write b in
  if Buffer.length b <= kept then (
    Buffer.clear b;
    Domain.DLS.set spare (Some b));
  written

(* The most an indent is, as JavaScript's JSON.stringify has it: past it, a
   reader gains nothing, and a deep value's lines grow past what is held. *)
let most_indent = 10

let run ?indent shape v =
  buffered @@ fun b ->
  match value b [] 0 shape v with
  | () -> (
      match indent with
      | Some indent when indent >= 1 ->
          Ok (indented ~indent:(Int.min indent most_indent) (Buffer.contents b))
      | Some _ | None -> Ok (Buffer.contents b))
  | exception Stop e -> Error e
