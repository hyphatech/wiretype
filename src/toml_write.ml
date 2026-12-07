(* Writing a value by its description as TOML 1.0, which every TOML reader
   reads: what JSON's writer refuses it refuses in the same words, and what
   TOML cannot say besides -- a null -- at its place. The value is walked into
   a tree first, since a table's lines are written before the tables inside
   it, whatever order its members were declared in, and a list is written as
   an array of tables only once each item is known to be a table. *)

module S = Shape
module P = Problem
module U = Unwritable
module E = Encode

type path = E.path

type scalar = Toml_tree.scalar =
  | Bool of bool
  | Int of int64
  | Float of float
  | String of string
  | Dated of Toml_tree.dated

type node = Scalar of scalar | Array of node list | Table of table

and table = {
  members : member list;
  declared : declared Lazy.t;  (** what an edit asks of a table alone *)
}

and member = {
  name : string;
  node : node;
  described : described;  (** what its value is written by *)
  default : bool;  (** written as its absent is, where that is asked for *)
}

and declared = Every | Only of string list
and described = Described : 'a S.t -> described

type st = {
  mutable naming : bool;
      (** a map's name is being written: text, as a key always is, so a date's
          kind writes it as JSON's writer does, as its text *)
  defaults : bool;  (** whether to find which members are at their absent *)
}

(* Any value as a tree of values, to be compared with what a document
   holds. *)
let rec to_value = function
  | Scalar s -> Toml_tree.scalar s
  | Array items -> Value.Array (List.map to_value items)
  | Table t ->
      Value.Object (List.map (fun m -> (m.name, to_value m.node)) t.members)

(* Whether two values read alike: an integer as the float it is whole as,
   a table's members in any order, each found by its name in a table of the
   other's, so a table of n members costs n, not n squared. *)
let rec same (a : Value.t) (b : Value.t) =
  match (a, b) with
  | Object x, Object y ->
      List.length x = List.length y
      &&
      let named = Hashtbl.create (List.length y) in
      List.iter
        (fun (k, w) -> if not (Hashtbl.mem named k) then Hashtbl.add named k w)
        y;
      List.for_all
        (fun (k, v) ->
          match Hashtbl.find_opt named k with
          | Some w -> same v w
          | None -> false)
        x
  | Array x, Array y -> List.length x = List.length y && List.for_all2 same x y
  | (Object _ | Array _), _ | _, (Object _ | Array _) -> false
  | ( ( Null | Bool _ | Int _ | Number _ | String _ | Date_time _ | Date _
      | Time _ ),
      _ ) ->
      Value.equal a b

(* The names an object's description writes, its union's cases' among them,
   so a document's member of another case is the value's to remove. *)
let rec declared : type o f. (o, f) S.fields -> string list -> string list =
 fun fields acc ->
  match fields with
  | S.Build _ | S.Unread -> acc
  | S.Mem (prev, m) -> (
      match m.access with
      | S.Write_only -> declared prev acc
      | S.Read_write | S.Read_only -> declared prev (m.name :: acc))
  | S.Cases (prev, S.Tagged t) ->
      declared prev
        (List.fold_left
           (fun acc (S.Case c) -> declared c.obj.fields acc)
           (t.name :: acc) t.cases)

let no_null path = E.fail path U.Unspellable "TOML has no null."

(* A member that writes as null is left out, which a reader reads as its
   absent: only where that writes as null too does it read back as itself. *)
let left_out path =
  E.fail path U.Unspellable
    "TOML has no null, and this member left out reads as another value."

let not_dated path expected =
  E.fail path U.Unspellable "TOML writes this as %s, and this is not one."
    expected

(* What a date's kind writes, as the date TOML writes: an instant an offset
   date-time, a date a local date. *)
let dated path (format : S.format option) node =
  let read expected wanted =
    match node with
    | Some (Scalar (String s)) -> (
        match Toml_tree.dated s with
        | Some d when wanted d -> Some (Scalar (Dated d))
        | Some _ | None -> not_dated path expected)
    | Some (Scalar (Bool _ | Int _ | Float _ | Dated _) | Array _ | Table _)
    | None ->
        not_dated path expected
  in
  match format with
  | Some S.Date_time ->
      read "an offset date-time" (function
        | Toml_tree.Date_time { offset_minutes = Some _; _ } -> true
        | Date_time { offset_minutes = None; _ } | Date _ | Time _ -> false)
  | Some S.Date ->
      read "a local date" (function
        | Toml_tree.Date _ -> true
        | Date_time _ | Time _ -> false)
  | Some
      (S.Duration | S.Uuid _ | S.Base64 | S.Base64url | S.Uri | S.Ipv4 | S.Ipv6)
  | None ->
      node

let text path s =
  if not (String.is_valid_utf_8 s) then E.not_utf8 path;
  Scalar (String s)

let rec value : type a. st -> path -> int -> a S.t -> a -> node option =
 fun st path depth shape v -> described st path depth 0 shape v

(* [selves] as JSON's writer counts it. *)
and described : type a. st -> path -> int -> int -> a S.t -> a -> node option =
 fun st path depth selves shape v ->
  match shape with
  | S.Null _ -> None
  | S.Bool -> Some (Scalar (Bool v))
  | S.Int bounds ->
      E.within path (Bounds.int bounds v);
      Some (Scalar (Int (Int64.of_int v)))
  | S.Int64 bounds ->
      E.within path (Bounds.int64 bounds v);
      Some (Scalar (Int v))
  | S.Number bounds ->
      (* TOML writes inf and nan, which a number reads as they are. *)
      E.within path (Bounds.number bounds v);
      Some (Scalar (Float v))
  | S.String length ->
      E.within path (Bounds.length length v);
      Some (text path v)
  | S.Enum (_, e) ->
      let w = e.word v in
      if List.exists (fun (w', _) -> String.equal w w') e.words then
        Some (text path w)
      else E.not_a_word path w
  | S.List l ->
      E.enter path depth;
      (match (l.min_items, l.max_items) with
      | None, None -> ()
      | min, max -> E.within path (Bounds.items ~min ~max (List.length v)));
      Some
        (Array
           (List.mapi
              (fun i x -> item st (P.Index i :: path) (depth + 1) l.elt x)
              v))
  | S.Tuple items ->
      E.enter path depth;
      Some (Array (List.rev (parts st path depth items v)))
  | S.Dict d ->
      E.enter path depth;
      (match (d.min_properties, d.max_properties) with
      | None, None -> ()
      | min, max -> E.within path (Bounds.members ~min ~max (List.length v)));
      Some
        (Table { members = entries st path depth d v; declared = lazy Every })
  | S.Nullable t -> (
      match v with
      | None -> None
      | Some x -> (
          match described st path depth selves t x with
          | Some n -> Some n
          | None -> E.null_as_none path))
  | S.Object (_, o) ->
      E.enter path depth;
      Some
        (Table
           {
             members = List.rev (members st path depth o v []);
             declared = lazy (Only (declared o.fields []));
           })
  | S.Any (about, a) -> (
      match a.pick with
      | Some f -> described st path depth selves (f v) v
      | None -> E.never_written path about)
  | S.Map (about, m) -> (
      match m.print with
      | None -> E.never_written path about
      | Some f -> (
          match f v with
          | Ok x ->
              let n = described st path depth selves m.inner x in
              if st.naming then n else dated path m.format n
          | Error e -> E.unspellable path e))
  | S.Value -> any path depth v
  | S.Rec l ->
      if selves >= E.max_selves then E.only_itself path
      else described st path depth (selves + 1) (Itself.force l) v

(* An item of an array, which TOML has no null for. *)
and item : type a. st -> path -> int -> a S.t -> a -> node =
 fun st path depth shape x ->
  match value st path depth shape x with Some n -> n | None -> no_null path

(* A map's entries, each said by its place in the list, as JSON's writer
   says it: its name is what could not be written, or written twice. *)
and entries : type k v.
    st -> path -> int -> (k, v) S.dict -> (k * v) list -> member list =
 fun st path depth d v ->
  let names = Hashtbl.create 8 in
  List.mapi
    (fun i (k, x) ->
      let at = P.Index i :: path in
      (* Set back however the name ends: a member's absent that cannot be
         written is caught, and what is written after it is no name. *)
      st.naming <- true;
      let name =
        Fun.protect
          ~finally:(fun () -> st.naming <- false)
          (fun () -> value st at depth d.key k)
      in
      match name with
      | Some (Scalar (String n)) ->
          if Hashtbl.mem names n then E.name_twice at (Text.quote n);
          Hashtbl.add names n ();
          {
            name = n;
            node = item st at (depth + 1) d.value x;
            described = Described d.value;
            default = false;
          }
      | Some n -> E.name_not_text at (inline_string n)
      | None -> E.name_not_text at "nothing, since TOML has no null")
    v

(* The items, each at its index, the last first. *)
and parts : type t f. st -> path -> int -> (t, f) S.items -> t -> node list =
 fun st path depth items v ->
  match items with
  | S.Items _ -> []
  | S.Item (prev, it) ->
      let before = parts st path depth prev v in
      let i = List.length before in
      item st (P.Index i :: path) (depth + 1) it.described (it.part v) :: before

(* The members, the last first: a union's tag, then the object's own, then
   the case's, as JSON's writer orders them. *)
and members : type o.
    st -> path -> int -> o S.obj -> o -> member list -> member list =
 fun st path depth o v acc ->
  match E.find_cases o.fields with
  | None -> base st path depth o.fields v acc
  | Some (E.Packed (S.Tagged t)) ->
      let c =
        match t.enc with
        | Some f -> f v
        | None -> E.member_never_written (P.Member t.name :: path)
      in
      let (S.Case_value (cm, k)) = t.enc_case c in
      if not (E.listed t.shape t.cases cm) then
        E.not_its_union (P.Member t.name :: path);
      let omitted = match t.omit with Some f -> f cm.tag | None -> false in
      let acc =
        if omitted then acc
        else member st path depth acc t.name t.shape cm.tag ~absent:t.absent
      in
      let acc = base st path depth o.fields v acc in
      members st path depth cm.obj k acc

and base : type o f.
    st -> path -> int -> (o, f) S.fields -> o -> member list -> member list =
 fun st path depth fields v acc ->
  match fields with
  | S.Build _ | S.Unread -> acc
  | S.Cases (prev, _) -> base st path depth prev v acc
  | S.Mem (prev, m) -> (
      let acc = base st path depth prev v acc in
      match (m.access, m.get) with
      | S.Write_only, _ -> acc
      | (S.Read_write | S.Read_only), None ->
          E.member_never_written (P.Member m.name :: path)
      | (S.Read_write | S.Read_only), Some enc ->
          let x = enc v in
          let omitted = match m.omit with Some f -> f x | None -> false in
          if omitted then acc
          else member st path depth acc m.name m.shape x ~absent:m.absent)

and member : type a.
    st ->
    path ->
    int ->
    member list ->
    string ->
    a S.t ->
    a ->
    absent:a option ->
    member list =
 fun st path depth acc name shape x ~absent ->
  let at = P.Member name :: path in
  if not (String.is_valid_utf_8 name) then E.not_utf8 at;
  match value st at (depth + 1) shape x with
  | Some n ->
      let default =
        st.defaults
        &&
        match absent with
        | None -> false
        | Some a -> (
            match value st at (depth + 1) shape a with
            | Some d -> same (to_value n) (to_value d)
            | None | (exception E.Stop _) -> false)
      in
      { name; node = n; described = Described shape; default } :: acc
  | None -> (
      match absent with
      | Some a -> (
          match value st at (depth + 1) shape a with
          | None -> acc
          | Some _ -> left_out at
          | exception E.Stop _ -> left_out at)
      | None -> left_out at)

(* Any value, held to what a reader takes as any description is. *)
and any path depth (v : Value.t) =
  match v with
  | Null -> None
  | Bool b -> Some (Scalar (Bool b))
  | Int n -> Some (Scalar (Int n))
  | Number f -> Some (Scalar (Float f))
  | String s -> Some (text path s)
  | Date_time d -> Some (Scalar (Dated (Date_time d)))
  | Date d -> Some (Scalar (Dated (Date d)))
  | Time t -> Some (Scalar (Dated (Time t)))
  | Array items ->
      E.enter path depth;
      Some
        (Array
           (List.mapi
              (fun i x ->
                let at = P.Index i :: path in
                match any at (depth + 1) x with
                | Some n -> n
                | None -> no_null at)
              items))
  | Object ms ->
      E.enter path depth;
      let names = Hashtbl.create 8 in
      Some
        (Table
           {
             members =
               List.map
                 (fun (name, x) ->
                   let at = P.Member name :: path in
                   if Hashtbl.mem names name then E.member_twice at;
                   Hashtbl.add names name ();
                   if not (String.is_valid_utf_8 name) then E.not_utf8 at;
                   match any at (depth + 1) x with
                   | Some node ->
                       {
                         name;
                         node;
                         described = Described S.Value;
                         default = false;
                       }
                   | None -> no_null at)
                 ms;
             declared = lazy Every;
           })

(* ------------------------------------------------------------------ *)
(* The text *)

and scalar b = function
  | Bool x -> Buffer.add_string b (if x then "true" else "false")
  | Int n -> Writing.int64 b n
  | Float f ->
      if Float.is_nan f then Buffer.add_string b "nan"
      else if Float.is_finite f then (
        (* A float is written as one, 1.0 and never 1, so a reader that
           types its numbers reads a float. *)
        let start = Buffer.length b in
        Text.number b f;
        let written = Buffer.sub b start (Buffer.length b - start) in
        if not (String.exists (fun c -> c = '.' || c = 'e') written) then
          Buffer.add_string b ".0")
      else Buffer.add_string b (if Float.sign_bit f then "-inf" else "inf")
  | String s -> Writing.string b s
  | Dated _ as d ->
      (* JSON's spelling without its quotes: RFC 3339's, which is TOML's, and
         which JSON writes of every date and time as a string. *)
      let quoted = Value.to_string (Toml_tree.scalar d) in
      Buffer.add_string b (String.sub quoted 1 (String.length quoted - 2))

and inline_string n =
  let b = Buffer.create 16 in
  inline b n;
  Buffer.contents b

and inline b = function
  | Scalar s -> scalar b s
  | Array [] -> Buffer.add_string b "[]"
  | Array items ->
      Buffer.add_char b '[';
      List.iteri
        (fun i n ->
          if i > 0 then Buffer.add_string b ", ";
          inline b n)
        items;
      Buffer.add_char b ']'
  | Table { members = []; _ } -> Buffer.add_string b "{}"
  | Table { members; _ } ->
      Buffer.add_string b "{ ";
      List.iteri
        (fun i m ->
          if i > 0 then Buffer.add_string b ", ";
          key b m.name;
          Buffer.add_string b " = ";
          inline b m.node)
        members;
      Buffer.add_string b " }"

(* A bare key where TOML allows one, else a quoted one. *)
and key b k =
  let bare = function
    | 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '_' | '-' -> true
    | _ -> false
  in
  if String.length k > 0 && String.for_all bare k then Buffer.add_string b k
  else Writing.string b k

(* A list written as an array of tables: one whose every item is a table. *)
let array_of_tables = function
  | [] -> false
  | items ->
      List.for_all
        (function Table _ -> true | Scalar _ | Array _ -> false)
        items

let elements_of = function
  | Array items when array_of_tables items ->
      Some
        (List.filter_map
           (function Table t -> Some t | Scalar _ | Array _ -> None)
           items)
  | Array _ | Scalar _ | Table _ -> None

(* A member written on its key's line, not under a header of its own. *)
let on_a_line (m : member) =
  match m.node with
  | Scalar _ -> true
  | Table _ -> false
  | Array items -> not (array_of_tables items)

let header b ~opening ~closing keys =
  if Buffer.length b > 0 then Buffer.add_char b '\n';
  Buffer.add_string b opening;
  List.iteri
    (fun i k ->
      if i > 0 then Buffer.add_char b '.';
      key b k)
    keys;
  Buffer.add_string b closing;
  Buffer.add_char b '\n'

(* A table's lines, then each table inside it. Its header is written unless
   [headed] -- the document, or an element of an array of tables, whose
   header is its caller's -- or unless it holds tables alone, which their
   own headers define. *)
let rec table b keys (t : table) ~headed =
  let tables_alone =
    (not (List.is_empty t.members)) && not (List.exists on_a_line t.members)
  in
  if not (headed || tables_alone) then header b ~opening:"[" ~closing:"]" keys;
  List.iter
    (fun (m : member) ->
      if on_a_line m then (
        key b m.name;
        Buffer.add_string b " = ";
        inline b m.node;
        Buffer.add_char b '\n'))
    t.members;
  List.iter
    (fun (m : member) ->
      match m.node with
      | Table sub -> table b (keys @ [ m.name ]) sub ~headed:false
      | Scalar _ | Array _ -> (
          match elements_of m.node with
          | Some elements -> tables_at b (keys @ [ m.name ]) elements
          | None -> ()))
    t.members

and tables_at b keys elements =
  List.iter
    (fun t ->
      header b ~opening:"[[" ~closing:"]]" keys;
      table b keys t ~headed:true)
    elements

let section b keys t = table b keys t ~headed:(List.is_empty keys)

let not_a_table =
  {
    U.at = [];
    code = U.Unspellable;
    message = "A TOML document is a table, and this is not written as one.";
  }

let tree ~defaults shape v =
  match value { naming = false; defaults } [] 0 shape v with
  | Some (Table t) -> Ok t
  | Some (Scalar _ | Array _) | None -> Error not_a_table
  | exception E.Stop u -> Error u

let node shape v =
  match value { naming = false; defaults = false } [] 0 shape v with
  | n -> n
  | exception E.Stop _ -> None

let run shape v =
  match tree ~defaults:false shape v with
  | Ok t ->
      E.buffered @@ fun b ->
      table b [] t ~headed:true;
      Ok (Buffer.contents b)
  | Error u -> Error u
