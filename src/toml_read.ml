(* A TOML document read by a description, walked over its parsed tree. It
   decides as JSON's reader does -- the same sentences, the same bounds, the
   problems in the order the document gives them -- so a description refuses
   a document in either format in the same words; the same-verdict rows hold
   the two walks to it. Where TOML says more than JSON, it is read as TOML
   means it: an integer is typed, a date is a value of its own, and nothing
   is null. *)

module S = Shape
module P = Problem
module T = Toml_tree

(* The problem that ends reading, as in JSON's reader: nesting past the
   limit. *)
exception Stop of P.t

(* One problem more than the limit: reading stops with those held. *)
exception Enough

type path = P.segment list (* innermost first *)

type st = {
  max_depth : int;
  max_problems : int;
  mutable problems : P.t list;  (** reversed *)
  mutable listed : int;
  mutable naming : bool;
      (** a map's name is being read: text, as a key always is, so a date's kind
          reads it as JSON's reader reads a name, from its text *)
}

let problem ~from path code message =
  {
    P.at = List.rev path;
    place = Some { P.offset = from; line = 0; column = 0 };
    code;
    message;
  }

let add st p =
  if st.listed >= st.max_problems then raise Enough;
  st.problems <- p :: st.problems;
  st.listed <- st.listed + 1

let report st ~from path code message = add st (problem ~from path code message)

let offset = function
  | T.Scalar { at; _ }
  | T.Array { at; _ }
  | T.Tables { at; _ }
  | T.Unheld { at; _ } ->
      at
  | T.Table t -> t.at

(* A list's items, whether written in brackets or as an array of tables. *)
let listed = function
  | T.Array { items; at; _ } -> Some (items, at)
  | T.Tables { elements; at } ->
      Some (List.map (fun t -> T.Table t) elements, at)
  | T.Scalar _ | T.Table _ | T.Unheld _ -> None

(* What a value is called where it is not what the description wants: JSON's
   words where TOML's value is JSON's too, and TOML's own for its dates and
   times. *)
let sort_found = function
  | T.Table _ -> Sentence.sort Object
  | T.Array _ | T.Tables _ -> Sentence.sort List
  | T.Unheld _ -> Sentence.sort Number
  | T.Scalar { value; _ } -> (
      match value with
      | T.Bool _ -> Sentence.sort Bool
      | T.Int _ | T.Float _ -> Sentence.sort Number
      | T.String _ -> Sentence.sort Text
      | T.Dated (T.Date_time { offset_minutes = Some _; _ }) ->
          "an offset date-time"
      | T.Dated (T.Date_time { offset_minutes = None; _ }) ->
          "a local date-time"
      | T.Dated (T.Date _) -> "a local date"
      | T.Dated (T.Time _) -> "a local time")

let mismatch st path node expected =
  report st ~from:(offset node) path P.Unexpected_type
    (Sentence.must_be_not expected ~found:(sort_found node));
  None

let checked st ~from path v = function
  | [] -> Some v
  | broken ->
      List.iter
        (fun (code, message) -> report st ~from path code message)
        broken;
      None

let past_type st ~from path ~negative holder =
  report st ~from path
    (if negative then P.Too_small else P.Too_large)
    (Sentence.past_type ~negative holder);
  None

(* Any value, as JSON's reader reads one: each number past what holds it
   refused, as nothing describes it, and read on as the double nearest it,
   as JSON's reader reads on past one. *)
let any st path node =
  let rec refuse path = function
    | T.Unheld { nearest; whole; at; _ } ->
        let code, message = T.unheld ~nearest ~whole in
        report st ~from:at path code message
    | T.Scalar _ -> ()
    | T.Array { items; _ } ->
        List.iteri (fun i n -> refuse (P.Index i :: path) n) items
    | T.Tables { elements; _ } ->
        List.iteri (fun i t -> refuse (P.Index i :: path) (T.Table t)) elements
    | T.Table t ->
        List.iter
          (fun (m : T.member) -> refuse (P.Member m.name :: path) m.value)
          t.members
  in
  refuse path node;
  T.value node

(* As JSON's reader cuts a path past the limit, so the two say a depth
   alike. *)
let enter path depth node st =
  if depth >= st.max_depth then
    let path, message = Sentence.too_deep ~max_depth:st.max_depth path in
    raise (Stop (problem ~from:(offset node) path P.Too_deep message))

(* A float's text as JSON would write its digits, where it is finite: TOML
   allows a sign and underscores between digits, which say nothing of its
   value. *)
let json_digits text ~at ~stop =
  let b = Buffer.create (stop - at) in
  String.iteri
    (fun i c ->
      match c with '_' -> () | '+' when i = 0 -> () | c -> Buffer.add_char b c)
    (String.sub text at (stop - at));
  Buffer.contents b

(* A float read as a whole number, decided as JSON decides one written with
   a fraction: from its digits, so [1.0000000000000000001] is no whole number
   though a double rounds it to one; below 2^53, where a double holds every
   whole number; past it, too large. *)
let whole_float st ~text ~at ~stop path ~of_float f =
  let negative = Float.sign_bit f in
  if Float.is_nan f then (
    report st ~from:at path P.Unexpected_type Sentence.not_whole;
    None)
  else if Float.is_finite f && not (Decode.whole (json_digits text ~at ~stop))
  then (
    report st ~from:at path P.Unexpected_type Sentence.not_whole;
    None)
  else if Float.compare (Float.abs f) 0x1p53 >= 0 then
    past_type st ~from:at path ~negative Fraction
  else Some (of_float f)

(* What a date or a time is read as by a kind over text: the text of a
   date-time with its offset where the kind is an instant, and of a local
   date where it is a date. Any other value, text among them, is not one:
   TOML writes a date as a date. *)
let dated (format : S.format option) node =
  (* JSON's spelling without its quotes, which it writes every date and time
     in. *)
  let text d =
    let quoted = Value.to_string (T.scalar d) in
    String.sub quoted 1 (String.length quoted - 2)
  in
  match (format, node) with
  | ( Some S.Date_time,
      T.Scalar
        ({
           value = T.Dated (T.Date_time { offset_minutes = Some _; _ }) as d;
           _;
         } as s) ) ->
      Ok (T.Scalar { s with value = T.String (text d) })
  | Some S.Date_time, _ -> Error "an offset date-time"
  | Some S.Date, T.Scalar ({ value = T.Dated (T.Date _) as d; _ } as s) ->
      Ok (T.Scalar { s with value = T.String (text d) })
  | Some S.Date, _ -> Error "a local date"
  | ( Some
        ( S.Duration | S.Uuid _ | S.Base64 | S.Base64url | S.Uri | S.Ipv4
        | S.Ipv6 ),
      _ )
  | None, _ ->
      Ok node

type 'a slot = Unset | Failed | Got of 'a

(* A member an object describes, for one reading of it: its value once
   read. *)
type ('o, 'a) reading = { mem : ('o, 'a) S.mem; mutable got : 'a slot }

(* An object's members for one reading of it, as its fields declare them,
   the last first: what builds its value once every member has been seen. *)
type (_, _) row =
  | Build : 'f -> ('o, 'f) row
  | Unread : ('o, 'f) row
  | Mem : ('o, 'a -> 'f) row * ('o, 'a) reading -> ('o, 'f) row
  | Cases : ('o, 'c -> 'f) row * 'c slot ref -> ('o, 'f) row

(* A name an object's reader looks for: a member it describes, or its
   union's tag, which the union has read already. *)
type member = Member : ('o, 'a) reading -> member | Tag of string

let name_of_member = function Member r -> r.mem.name | Tag name -> name

let member_named members name =
  List.find_opt (fun m -> String.equal (name_of_member m) name) members

type hook = from:int -> T.member list -> member list * S.unknown * (int -> unit)

(* The members of a row, in the order they were declared, before [acc]. *)
let rec declared : type o f. (o, f) row -> member list -> member list =
 fun row acc ->
  match row with
  | Build _ | Unread -> acc
  | Mem (prev, r) -> declared prev (Member r :: acc)
  | Cases (prev, _) -> declared prev acc

let rec value : type a.
    st -> string -> path -> int -> a S.t -> T.node -> a option =
 fun st text path depth shape node -> described st text path depth 0 shape node

(* [selves] counts the descriptions of themselves gone through since a value
   was begun, as JSON's reader counts them. *)
and described : type a.
    st -> string -> path -> int -> int -> a S.t -> T.node -> a option =
 fun st text path depth selves shape node ->
  match (shape, node) with
  | S.Null _, _ -> mismatch st path node (Sentence.sort Null)
  | S.Bool, T.Scalar { value = T.Bool b; _ } -> Some b
  | S.Bool, _ -> mismatch st path node (Sentence.sort Bool)
  | S.Int b, T.Scalar { value = T.Int n; at = from; _ } ->
      if
        Int64.compare n (Int64.of_int Int.min_int) >= 0
        && Int64.compare n (Int64.of_int Int.max_int) <= 0
      then
        let n = Int64.to_int n in
        checked st ~from path n (Bounds.int b n)
      else past_type st ~from path ~negative:(Int64.compare n 0L < 0) Int
  | S.Int b, T.Scalar { value = T.Float f; at = from; stop } -> (
      match
        whole_float st ~text ~at:from ~stop path ~of_float:Float.to_int f
      with
      | Some n -> checked st ~from path n (Bounds.int b n)
      | None -> None)
  | S.Int _, T.Unheld { nearest; whole; at = from; _ } ->
      past_type st ~from path ~negative:(Float.sign_bit nearest)
        (if whole then Int else Fraction)
  | S.Int _, _ -> mismatch st path node (Sentence.sort Whole)
  | S.Int64 b, T.Scalar { value = T.Int n; at = from; _ } ->
      checked st ~from path n (Bounds.int64 b n)
  | S.Int64 b, T.Scalar { value = T.Float f; at = from; stop } -> (
      match
        whole_float st ~text ~at:from ~stop path ~of_float:Int64.of_float f
      with
      | Some n -> checked st ~from path n (Bounds.int64 b n)
      | None -> None)
  | S.Int64 _, T.Unheld { nearest; whole; at = from; _ } ->
      past_type st ~from path ~negative:(Float.sign_bit nearest)
        (if whole then Int64 else Fraction)
  | S.Int64 _, _ -> mismatch st path node (Sentence.sort Whole)
  | S.Number b, T.Scalar { value = T.Float f; at = from; _ } ->
      checked st ~from path f (Bounds.number b f)
  | S.Number b, T.Scalar { value = T.Int n; at = from; _ } ->
      (* A person writes [budget = 20], read as JSON reads its digits:
         where a double is it exactly. *)
      let f = Int64.to_float n in
      if Value.equal (Value.Int n) (Value.Number f) then
        checked st ~from path f (Bounds.number b f)
      else past_type st ~from path ~negative:(Int64.compare n 0L < 0) Exactly
  | S.Number _, T.Unheld { nearest; whole = true; at = from; _ } ->
      (* TOML's grammar makes an integer past 64 bits an error, which JSON's
         does not. *)
      past_type st ~from path ~negative:(Float.sign_bit nearest) Int64
  | S.Number _, T.Unheld { nearest; whole = false; at = from; _ } ->
      past_type st ~from path ~negative:(Float.sign_bit nearest) Float
  | S.Number _, _ -> mismatch st path node (Sentence.sort Number)
  | S.String l, T.Scalar { value = T.String s; at = from; _ } ->
      checked st ~from path s (Bounds.length l s)
  | S.String _, _ -> mismatch st path node (Sentence.sort Text)
  | S.Enum (_, e), T.Scalar { value = T.String w; at = from; _ } -> (
      match List.assoc_opt w e.words with
      | Some v -> Some v
      | None ->
          report st ~from path P.Unknown_word
            (Sentence.one_of (List.map (fun (w, _) -> Text.quote w) e.words));
          None)
  | S.Enum (_, e), _ ->
      mismatch st path node
        ("one of "
        ^ Sentence.either (List.map (fun (w, _) -> Text.quote w) e.words))
  | S.List l, (T.Array _ | T.Tables _) ->
      let items, from = Option.value (listed node) ~default:([], 0) in
      enter path depth node st;
      let read =
        List.mapi
          (fun i item ->
            value st text (P.Index i :: path) (depth + 1) l.elt item)
          items
      in
      let within =
        checked st ~from path ()
          (Bounds.items ~min:l.min_items ~max:l.max_items (List.length items))
      in
      if Option.is_some within && List.for_all Option.is_some read then
        Some (List.filter_map Fun.id read)
      else None
  | S.List _, _ -> mismatch st path node (Sentence.sort List)
  | S.Tuple items, (T.Array _ | T.Tables _) ->
      let nodes, from = Option.value (listed node) ~default:([], 0) in
      enter path depth node st;
      let nodes = Array.of_list nodes in
      let arity, built = tuple st text path depth items nodes in
      let n = Array.length nodes in
      if n = arity then built
      else (
        report st ~from path
          (if n < arity then P.Too_few else P.Too_many)
          (Sentence.exactly_items arity);
        None)
  | S.Tuple _, _ -> mismatch st path node (Sentence.sort List)
  | S.Dict d, T.Table t ->
      enter path depth node st;
      dict st text path depth d t
  | S.Dict _, _ -> mismatch st path node (Sentence.sort Object)
  | S.Nullable t, _ ->
      (* TOML has no null: a value that is there is the value. *)
      Option.map Option.some (described st text path depth selves t node)
  | S.Object (_, o), T.Table t -> (
      enter path depth node st;
      match Encode.find_cases o.fields with
      | None -> plain st text path depth o t
      | Some (Encode.Packed _) -> cased st text path depth o t)
  | S.Object _, _ -> mismatch st path node (Sentence.sort Object)
  | S.Any (_, a), _ -> (
      let pick =
        match node with
        | T.Scalar { value = T.Bool _; _ } -> a.bool
        | T.Scalar { value = T.Int _ | T.Float _; _ } | T.Unheld _ -> a.number
        | T.Scalar { value = T.String _ | T.Dated _; _ } -> a.string
        | T.Array _ | T.Tables _ -> a.array
        | T.Table _ -> a.object_
      in
      match pick with
      | Some t -> described st text path depth selves t node
      | None -> mismatch st path node (Sentence.either (Sentence.sorts a)))
  | S.Map (_, m), _ -> (
      let from = offset node in
      match m.parse with
      | None ->
          report st ~from path P.Malformed Sentence.cannot_read_here;
          None
      | Some parse -> (
          match if st.naming then Ok node else dated m.format node with
          | Error expected -> mismatch st path node expected
          | Ok inner -> (
              match described st text path depth selves m.inner inner with
              | None -> None
              | Some x -> (
                  match parse x with
                  | Ok y -> Some y
                  | Error message ->
                      report st ~from path P.Malformed message;
                      None))))
  | S.Value, _ -> Some (any st path node)
  | S.Rec l, _ ->
      if selves >= Encode.max_selves then (
        report st ~from:(offset node) path P.Malformed Sentence.only_itself;
        None)
      else described st text path depth (selves + 1) (Itself.force l) node

(* A tuple's items, each by its own description at its index, the first
   first; those past the description's are not read. *)
and tuple : type t f.
    st ->
    string ->
    path ->
    int ->
    (t, f) S.items ->
    T.node array ->
    int * f option =
 fun st text path depth items nodes ->
  match items with
  | S.Items f -> (0, Some f)
  | S.Item (prev, it) -> (
      let i, f = tuple st text path depth prev nodes in
      let v =
        if i < Array.length nodes then
          value st text (P.Index i :: path) (depth + 1) it.described nodes.(i)
        else None
      in
      (i + 1, match (f, v) with Some f, Some v -> Some (f v) | _ -> None))

(* A map's members in the document's order, each name read by the key's
   description where the name is: as JSON reads a name, as text. Two names
   read as one key are refused as JSON's reader refuses them. *)
and dict : type k v.
    st ->
    string ->
    path ->
    int ->
    (k, v) S.dict ->
    T.table ->
    (k * v) list option =
 fun st text path depth d t ->
  let spelling k =
    match d.key with
    | S.String _ -> None
    | S.Null _ | S.Bool | S.Int _ | S.Int64 _ | S.Number _ | S.Enum _ | S.List _
    | S.Tuple _ | S.Dict _ | S.Nullable _ | S.Object _ | S.Any _ | S.Map _
    | S.Value | S.Rec _ ->
        Result.to_option (Encode.run d.key k)
  in
  let spellings = Hashtbl.create 16 in
  let items = ref [] and failed = ref false and n = ref 0 in
  List.iter
    (fun (m : T.member) ->
      let at = P.Member m.name :: path in
      let name =
        T.Scalar { value = T.String m.name; at = m.key_at; stop = m.key_at }
      in
      let k = key st text (P.Name m.name :: path) d.key name in
      match Option.bind k spelling with
      | Some w when Hashtbl.mem spellings w ->
          report st ~from:m.key_at at P.Repeated_member Sentence.repeated_member
      | w ->
          Option.iter (fun w -> Hashtbl.replace spellings w ()) w;
          (match (k, value st text at (depth + 1) d.value m.value) with
          | Some k, Some v -> items := (k, v) :: !items
          | _ -> failed := true);
          incr n)
    t.members;
  let within =
    checked st ~from:t.at path ()
      (Bounds.members ~min:d.min_properties ~max:d.max_properties !n)
  in
  match within with
  | Some () when not !failed -> Some (List.rev !items)
  | Some () | None -> None

(* A name read by a description as JSON's reader reads one: as a value of
   its own, whose problems are said where the name is. *)
and key : type k. st -> string -> path -> k S.t -> T.node -> k option =
 fun st text at shape name ->
  st.naming <- true;
  let k =
    match value st text at 0 shape name with
    | v -> v
    | exception Stop p ->
        add st p;
        None
  in
  st.naming <- false;
  k

(* An object's row for one reading of it. A union's members are known once
   its tag is read, so [hook] is given what decides them. *)
and start : type o f.
    st ->
    string ->
    path ->
    int ->
    (o, f) S.fields ->
    hook option ref ->
    (o, f) row =
 fun st text path depth fields hook ->
  match fields with
  | S.Build f -> Build f
  | S.Unread -> Unread
  | S.Mem (prev, mem) ->
      Mem (start st text path depth prev hook, { mem; got = Unset })
  | S.Cases (prev, cases) ->
      let slot = ref Unset in
      hook :=
        Some
          (fun ~from members ->
            choose st text path depth ~from cases slot members);
      Cases (start st text path depth prev hook, slot)

(* A member's value, read from its node. *)
and set st text path depth node = function
  | Tag _ -> ()
  | Member r -> (
      match r.mem.access with
      (* The server's to give: one a client sends back is not read, and
         reads as its absent. *)
      | S.Read_only -> ()
      | S.Read_write | S.Write_only ->
          let at = P.Member r.mem.name :: path in
          r.got <-
            (match value st text at (depth + 1) r.mem.shape node with
            | Some v -> Got v
            | None -> Failed))

(* The object's value, once every member has been seen: what is missing is
   said then, in the order the members were declared. *)
and finish : type o f. st -> path -> from:int -> (o, f) row -> f option =
 fun st path ~from row ->
  match row with
  | Build f -> Some f
  | Unread ->
      report st ~from path P.Malformed Sentence.written_never_read;
      None
  | Mem (prev, r) -> (
      let f = finish st path ~from prev in
      match (f, r.got, r.mem.absent) with
      | _, Unset, None ->
          report st ~from
            (P.Member r.mem.name :: path)
            P.Required Sentence.required;
          None
      | Some f, Got v, _ | Some f, Unset, Some v -> Some (f v)
      | Some _, Failed, _ | None, (Got _ | Failed | Unset), _ -> None)
  | Cases (prev, slot) -> (
      let f = finish st path ~from prev in
      match (f, !slot) with
      | Some f, Got c -> Some (f c)
      | Some _, (Failed | Unset) | None, _ -> None)

(* The union's tag, wherever the table has it, decides the case whose
   members the rest are, as JSON's reader decides it. *)
and choose : type o c.
    st ->
    string ->
    path ->
    int ->
    from:int ->
    (o, c) S.cases ->
    c slot ref ->
    T.member list ->
    member list * S.unknown * (int -> unit) =
 fun st text path depth ~from (S.Tagged t) slot members ->
  let at = P.Member t.name :: path in
  (* A tag is matched as TOML writes it, which writes [nan] and [inf] and a
     date as a date. One it cannot write is in no document, so no case is
     read by it: the combinators refuse one where the union is built, and a
     union built directly leaves the case out, and an absent tag with it. *)
  let tag_value tag =
    Option.map Toml_write.to_value (Toml_write.node t.shape tag)
  in
  (* As JSON spells a tag, in the same words, but for a number JSON has
     none for, which is spelt as TOML writes it. *)
  let spelt = function
    | Value.Number f when not (Float.is_finite f) ->
        let b = Buffer.create 4 in
        Toml_write.inline b (Toml_write.Scalar (Toml_write.Float f));
        Buffer.contents b
    | v -> Value.to_string v
  in
  let cases =
    List.filter_map
      (fun (S.Case cm as c) -> Option.map (fun v -> (v, c)) (tag_value cm.tag))
      t.cases
  in
  let tag_node =
    List.find_map
      (fun (m : T.member) ->
        if String.equal m.name t.name then Some m.value else None)
      members
  in
  let given =
    match tag_node with
    | Some node -> Some (any st at node)
    | None -> Option.bind t.absent tag_value
  in
  let the_tag = Tag t.name in
  let refused () =
    slot := Failed;
    ([ the_tag ], S.Skip, fun _from -> ())
  in
  match given with
  | None ->
      report st ~from at P.Required Sentence.required;
      refused ()
  | Some v -> (
      match List.find_opt (fun (tv, _) -> Value.equal tv v) cases with
      | None ->
          (* A tag no case has is at its value where it is given, and at the
             table where the absent one is taken. *)
          report st
            ~from:
              (match tag_node with Some node -> offset node | None -> from)
            at P.Unknown_word
            (Sentence.one_of (List.map (fun (tv, _) -> spelt tv) cases));
          refused ()
      | Some (_, S.Case cm) -> (
          (* A case's own union is not read: an object has one union. *)
          let row = start st text path depth cm.obj.fields (ref None) in
          ( declared row [ the_tag ],
            cm.obj.unknown,
            fun from ->
              slot :=
                match (finish st path ~from row, cm.build) with
                | Some x, Some build -> Got (build x)
                | Some _, None ->
                    report st ~from at P.Malformed
                      Sentence.case_written_never_read;
                    Failed
                | None, (Some _ | None) -> Failed )))

and unknown st ~from at (policy : S.unknown) =
  match policy with
  | S.Skip -> ()
  | S.Refuse -> report st ~from at P.Unknown_member Sentence.unknown_member

and plain : type o.
    st -> string -> path -> int -> o S.obj -> T.table -> o option =
 fun st text path depth o t ->
  let row = start st text path depth o.fields (ref None) in
  let described = declared row [] in
  List.iter
    (fun (m : T.member) ->
      match member_named described m.name with
      | Some d -> set st text path depth m.value d
      | None -> unknown st ~from:m.key_at (P.Member m.name :: path) o.unknown)
    t.members;
  finish st path ~from:t.at row

and cased : type o.
    st -> string -> path -> int -> o S.obj -> T.table -> o option =
 fun st text path depth o t ->
  let hook = ref None in
  let row = start st text path depth o.fields hook in
  let own, case_unknown, fill =
    match !hook with
    | Some h -> h ~from:t.at t.members
    | None -> ([], S.Skip, fun _from -> ())
  in
  let described = declared row own in
  (* A member neither describes is refused where either refuses one. *)
  let policy =
    match (o.unknown, case_unknown) with
    | S.Skip, S.Skip -> S.Skip
    | S.Refuse, _ | _, S.Refuse -> S.Refuse
  in
  List.iter
    (fun (m : T.member) ->
      match member_named described m.name with
      | Some d -> set st text path depth m.value d
      | None -> unknown st ~from:m.key_at (P.Member m.name :: path) policy)
    t.members;
  fill t.at;
  finish st path ~from:t.at row

let node shape ~text n =
  let st =
    {
      max_depth = T.deepest;
      max_problems = 0;
      problems = [];
      listed = 0;
      naming = false;
    }
  in
  match value st text [] 0 shape n with
  | Some v when List.is_empty st.problems -> Some v
  | Some _ | None -> None
  | exception (Stop _ | Enough) -> None

let run ~max_depth ~max_problems shape (doc : T.t) =
  let st =
    {
      max_depth = Int.max 0 (Int.min max_depth T.deepest);
      max_problems = Int.max 0 max_problems;
      problems = [];
      listed = 0;
      naming = false;
    }
  in
  let read =
    match value st doc.text [] 0 shape (T.Table doc.root) with
    | exception Stop p -> Error [ p ]
    | exception Enough ->
        let message =
          Sentence.too_many_problems ~max_problems:st.max_problems
        in
        Error
          (List.rev
             ({ P.at = []; place = None; code = P.Too_many_problems; message }
             :: st.problems))
    | Some v when List.is_empty st.problems -> Ok v
    | Some _ | None -> (
        match st.problems with
        | [] ->
            Error
              [
                {
                  P.at = [];
                  place = None;
                  code = P.Malformed;
                  message = Sentence.could_not_read;
                };
              ]
        | problems -> Error (List.rev problems))
  in
  Result.map_error (Place.locate doc.text) read
