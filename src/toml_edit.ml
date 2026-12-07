(* A value written into a document as a person would edit it: the value's
   tree, as Toml.encode would write it, is compared with the document's, and
   only where the two read differently is the text changed -- a value
   replaced in place, a member's lines removed, a new one added beside its
   table's last -- so every comment, space and spelling elsewhere stays. *)

module T = Toml_tree
module W = Toml_write

(* What text put in needs before it, which only the text it lands in says,
   once every edit is in order: a line starts a line, and a section starts
   one after a blank line, one and no more, unless nothing is before it. At one place, lines
   go before sections, so a table's lines are never read as a section's. *)
type lead = Bare | Line | Section
type edit = { start : int; stop : int; lead : lead; text : string }

type ctx = {
  s : string;
  nl : string;  (** the document's line end, so a line added ends alike *)
  mutable edits : edit list;  (** the last first *)
  mutable removed : T.table list;
      (** each table removed, so a table added after a region is put after what
          of it stays *)
}

let emit ?(lead = Bare) c start stop text =
  c.edits <- { start; stop; lead; text } :: c.edits

(* ------------------------------------------------------------------ *)
(* Lines *)

let line_start s p =
  if p <= 0 then 0
  else
    match String.rindex_from_opt s (p - 1) '\n' with
    | Some i -> i + 1
    | None -> 0

(* Past the newline that ends the line [p] is on: after a value, its
   comment, since TOML puts one expression on a line. *)
let line_end s p =
  match String.index_from_opt s p '\n' with
  | Some i -> i + 1
  | None -> String.length s

let only_space s ~from ~until =
  let rec go i =
    i >= until
    || match s.[i] with ' ' | '\t' | '\r' | '\n' -> go (i + 1) | _ -> false
  in
  go from

let first_word s ~from ~until =
  let rec go i =
    if i >= until then i
    else match s.[i] with ' ' | '\t' -> go (i + 1) | _ -> i
  in
  go from

let is_blank s ~from ~until = only_space s ~from ~until

let is_comment s ~from ~until =
  let i = first_word s ~from ~until in
  i < until && Char.equal s.[i] '#'

(* The comment lines right above the line at [p], with no blank line
   between: what says what that line is, and goes with it. *)
let rec attached s p =
  if p <= 0 then p
  else
    let above = line_start s (p - 1) in
    if is_comment s ~from:above ~until:p then attached s above else p

(* Where the text before [p] last says something: blank lines above [p]
   skipped. *)
let rec content_end s p =
  let len = String.length s in
  if p <= 0 then 0
  else if p = len && not (Char.equal s.[len - 1] '\n') then p
  else
    let above = line_start s (p - 1) in
    if is_blank s ~from:above ~until:p then content_end s above else p

(* ------------------------------------------------------------------ *)
(* What a member is in the text *)

(* Where a value written on its key's line is: a scalar, an array in
   brackets, an inline table. *)
let span = function
  | T.Scalar { at; stop; _ }
  | T.Array { at; stop; _ }
  | T.Unheld { at; stop; _ } ->
      Some (at, stop)
  | T.Table { at; given = Inline { stop }; _ } -> Some (at, stop)
  | T.Table { given = Root _ | Header _ | Element _ | Implicit | Dotted; _ }
  | T.Tables _ ->
      None

(* A table under a header of its own, or as a step of one: in a section
   of its own, not among its parent's lines. *)
let sectioned = function
  | T.Table { given = Header _ | Element _ | Implicit | Root _; _ } | T.Tables _
    ->
      true
  | T.Table { given = Dotted | Inline _; _ }
  | T.Scalar _ | T.Array _ | T.Unheld _ ->
      false

let remove_line c ~key_at ~stop =
  let s = c.s in
  emit c (attached s (line_start s key_at)) (line_end s stop) ""

(* A table's section, from its header -- and the comment above it -- to the
   next header, whose own comment stays. *)
let remove_section c ~header ~stop =
  let s = c.s in
  let start = attached s (line_start s header) in
  let stop = if stop < String.length s then attached s stop else stop in
  emit c start (Int.max stop (line_end s header)) ""

let rec remove c (m : T.member) =
  match (span m.value, m.value) with
  | Some (_, stop), _ -> remove_line c ~key_at:m.key_at ~stop
  | None, T.Tables { elements; _ } -> List.iter (remove_table c) elements
  | None, T.Table t -> remove_table c t
  | None, (T.Scalar _ | T.Array _ | T.Unheld _) -> ()

and remove_table c (t : T.table) =
  c.removed <- t :: c.removed;
  match t.given with
  | Header { header; stop } ->
      remove_section c ~header ~stop;
      List.iter (outside c) t.members
  | Element { stop } ->
      remove_section c ~header:t.at ~stop;
      List.iter (outside c) t.members
  | Root _ | Implicit | Dotted | Inline _ -> List.iter (remove c) t.members

(* What of a removed section's table is not in its section: the tables
   under headers of their own. *)
and outside c (m : T.member) =
  match m.value with
  | T.Table { given = Dotted; members; _ } -> List.iter (outside c) members
  | node -> if sectioned node then remove c m

(* ------------------------------------------------------------------ *)
(* Where what is added goes *)

type layout = { indent : string; sep : string }

let plain = { indent = ""; sep = " = " }

(* The last line a table's own members are written on, in its section: its
   own values', and those of the tables its dotted keys make. *)
let rec last_line (t : T.table) =
  List.fold_left
    (fun last (m : T.member) ->
      let here =
        match (span m.value, m.value) with
        | Some (at, stop), _ -> Some (m.key_at, at, stop)
        | None, T.Table ({ given = Dotted; _ } as t) -> last_line t
        | None, (T.Table _ | T.Tables _ | T.Scalar _ | T.Array _ | T.Unheld _)
          ->
            None
      in
      match (last, here) with
      | Some (k, _, _), Some (k', _, _) when k' > k -> here
      | None, Some _ -> here
      | (Some _ | None), _ -> last)
    None t.members

(* A line laid out as the one with its key at [key_at] and its value at
   [at]: indented as it is, its '=' spaced as it is. *)
let layout_of s ~key_at ~at =
  let start = line_start s key_at in
  let indent =
    String.sub s start (first_word s ~from:start ~until:key_at - start)
  in
  let rec back i =
    if i > start && (Char.equal s.[i - 1] ' ' || Char.equal s.[i - 1] '\t') then
      back (i - 1)
    else i
  in
  let eq = back at in
  let eq =
    if eq > start && Char.equal s.[eq - 1] '=' then back (eq - 1) else at
  in
  { indent; sep = String.sub s eq (at - eq) }

(* Where a table's region ends: its section, and every section of the
   tables inside it that stays. *)
let rec region c (t : T.table) =
  (* A table is the one removed, not one given at the same byte: the
     document and a dotted table first given on its first line both are. *)
  if List.memq t c.removed then 0
  else
    let own =
      match t.given with
      | Root { stop } | Header { stop; _ } | Element { stop } | Inline { stop }
        ->
          stop
      | Implicit | Dotted -> 0
    in
    List.fold_left
      (fun r (m : T.member) ->
        match m.value with
        | T.Table t -> Int.max r (region c t)
        | T.Tables { elements; _ } ->
            List.fold_left (fun r e -> Int.max r (region c e)) r elements
        | T.Scalar _ | T.Array _ | T.Unheld _ -> r)
      own t.members

(* How a table takes a member added to it. *)
type kind =
  | Section of { lines_at : int; before_header : bool }
      (** the document's, a header's or an element's: a line after its last, a
          table in a section of its own after its region *)
  | Dotted_in of { lines_at : int }
      (** a table of dotted keys: a line among its parent's, a table too *)
  | Headless  (** a step of a header: a section of its own, made for it *)

type where = {
  keys : string list;  (** the table's path from the document *)
  prefix : string list;  (** its path from the section its lines are in *)
  kind : kind;
  layout : layout;
  around : T.table list;
      (** the tables whose region a table added goes after, once what is removed
          is gone *)
}

let layout_in s t ~default =
  match last_line t with
  | Some (key_at, at, _) -> layout_of s ~key_at ~at
  | None -> default

let lines_after s t ~default =
  match last_line t with
  | Some (_, _, stop) -> line_end s stop
  | None -> default

let section_where s ~keys (t : T.table) =
  let lines_at, before_header =
    match t.given with
    | Root { stop } -> (
        match last_line t with
        | Some (_, _, value_stop) -> (line_end s value_stop, false)
        | None when stop < String.length s -> (attached s stop, true)
        | None -> (String.length s, false))
    | Header { header; _ } ->
        (lines_after s t ~default:(line_end s header), false)
    | Element _ | Implicit | Dotted | Inline _ ->
        (lines_after s t ~default:(line_end s t.at), false)
  in
  {
    keys;
    prefix = [];
    kind = Section { lines_at; before_header };
    layout = layout_in s t ~default:plain;
    around = [ t ];
  }

(* ------------------------------------------------------------------ *)
(* Adding *)

let crlf c text =
  if String.equal c.nl "\n" then text
  else String.concat c.nl (String.split_on_char '\n' text)

(* Lines put in at [p], which is the start of a line or the end of the
   text. *)
let insert c p text = emit ~lead:Line c p p text

let line c (w : where) (m : W.member) =
  let b = Buffer.create 64 in
  Buffer.add_string b w.layout.indent;
  List.iteri
    (fun i k ->
      if i > 0 then Buffer.add_char b '.';
      W.key b k)
    (w.prefix @ [ m.name ]);
  Buffer.add_string b w.layout.sep;
  W.inline b m.node;
  Buffer.add_string b c.nl;
  Buffer.contents b

(* Where a table was first given in a section, with the comment above it:
   the earliest a section added for it goes, so one added once every section
   it had is removed takes their place, after the lines above them. *)
let given_at s (t : T.table) =
  match t.given with
  | Header _ | Element _ | Implicit -> attached s (line_start s t.at)
  | Root _ | Dotted | Inline _ -> 0

(* Sections after a table's region, a blank line before each, and never
   before the table's own lines, which a header would take for its own. *)
let sections c (w : where) write =
  let b = Buffer.create 256 in
  write b;
  if Buffer.length b > 0 then
    let s = c.s in
    let r = List.fold_left (fun r t -> Int.max r (region c t)) 0 w.around in
    let r = if r < String.length s then attached s r else r in
    (* Back past the blank lines after what the table keeps, but never past
       where it was given, which is after its parent's lines. *)
    let given =
      List.fold_left (fun r t -> Int.max r (given_at s t)) 0 w.around
    in
    let lines_at =
      match w.kind with
      | Section { lines_at; _ } | Dotted_in { lines_at } -> lines_at
      | Headless -> 0
    in
    let p = Int.max (Int.max (content_end s r) given) lines_at in
    emit ~lead:Section c p p (crlf c (Buffer.contents b))

let add c (w : where) (adds : W.member list) =
  match w.kind with
  | Dotted_in { lines_at } ->
      List.iter (fun m -> insert c lines_at (line c w m)) adds
  | Headless ->
      if not (List.is_empty adds) then
        sections c w (fun b ->
            W.section b w.keys { members = adds; declared = lazy Every })
  | Section { lines_at; before_header } ->
      let lines, tables =
        List.partition
          (fun (m : W.member) ->
            match (m.node, W.elements_of m.node) with
            | W.Table _, _ | _, Some _ -> false
            | (W.Scalar _ | W.Array _), None -> true)
          adds
      in
      if not (List.is_empty lines) then
        insert c lines_at
          (String.concat "" (List.map (line c w) lines)
          ^ if before_header then c.nl else "");
      sections c w (fun b ->
          List.iter
            (fun (m : W.member) ->
              let keys = w.keys @ [ m.name ] in
              match (m.node, W.elements_of m.node) with
              | W.Table t, _ -> W.section b keys t
              | _, Some elements -> W.tables_at b keys elements
              | (W.Scalar _ | W.Array _), None -> ())
            tables)

(* ------------------------------------------------------------------ *)
(* The walk *)

let declares (t : W.table) name =
  match Lazy.force t.declared with
  | Every -> true
  | Only names -> List.exists (String.equal name) names

(* What became of a member the document holds. *)
type outcome = Kept | Removed | Added_afresh of W.member

(* What a table holds once the value is written into it: one given by dotted
   keys or by a header's path has no line of its own, and goes with its last
   member. *)
type remains = Members | Empty

let rec table c (w : where) (d : T.table) (n : W.table) =
  let held = Hashtbl.create 8 in
  List.iter (fun (m : T.member) -> Hashtbl.replace held m.name m) d.members;
  let written = Hashtbl.create 8 in
  let adds, kept =
    List.fold_left
      (fun (adds, kept) (m : W.member) ->
        Hashtbl.replace written m.name ();
        match Hashtbl.find_opt held m.name with
        | None -> if m.default then (adds, kept) else (m :: adds, kept)
        | Some dm -> (
            match change c w dm m with
            | Kept -> (adds, true)
            | Removed -> (adds, kept)
            | Added_afresh m -> (m :: adds, kept)))
      ([], false) n.members
  in
  let kept =
    List.fold_left
      (fun kept (dm : T.member) ->
        if Hashtbl.mem written dm.name then kept
        else if declares n dm.name then (
          remove c dm;
          kept)
        else true)
      kept d.members
  in
  let adds = List.rev adds in
  add c w adds;
  if kept || not (List.is_empty adds) then Members else Empty

(* Whether the document's member, read by the description the value's is
   written by and written again, is the value's: one instant at another
   offset, which an instant keeps no trace of, is the value; at another
   offset, any value is another. *)
and reads_as c (dm : T.member) (m : W.member) =
  let (W.Described shape) = m.described in
  match
    Option.bind (Toml_read.node shape ~text:c.s dm.value) (W.node shape)
  with
  | Some n -> W.same (W.to_value n) (W.to_value m.node)
  | None -> false

(* A member the document holds, and the value's. A table with no line of its
   own that the value keeps but empties is added again as a table is, and
   empty: what empties it is every member at its default, and a member at its
   default is not written into a document. *)
and change c w (dm : T.member) (m : W.member) =
  if W.same (T.value dm.value) (W.to_value m.node) || reads_as c dm m then Kept
  else if m.default then (
    remove c dm;
    Removed)
  else
    let again () =
      remove c dm;
      Added_afresh m
    in
    let kept_or_empty nt = function
      | Members -> Kept
      | Empty -> Added_afresh { m with node = W.Table { nt with members = [] } }
    in
    match (span dm.value, dm.value, m.node) with
    | Some (at, stop), _, _ ->
        let b = Buffer.create 64 in
        W.inline b m.node;
        emit c at stop (Buffer.contents b);
        Kept
    | None, T.Table ({ given = Dotted; _ } as t), W.Table nt ->
        let s = c.s in
        let lines_at =
          match w.kind with
          | Section { lines_at; _ } | Dotted_in { lines_at } -> lines_at
          | Headless -> line_end s t.at
        in
        kept_or_empty nt
          (table c
             {
               w with
               keys = w.keys @ [ dm.name ];
               prefix = w.prefix @ [ dm.name ];
               kind = Dotted_in { lines_at = lines_after s t ~default:lines_at };
               layout = layout_in s t ~default:w.layout;
             }
             t nt)
    | ( None,
        T.Table ({ given = Header _ | Element _ | Root _; _ } as t),
        W.Table nt ) -> (
        match
          table c (section_where c.s ~keys:(w.keys @ [ dm.name ]) t) t nt
        with
        | Members | Empty -> Kept)
    | None, T.Table ({ given = Implicit; _ } as t), W.Table nt ->
        kept_or_empty nt
          (table c
             {
               keys = w.keys @ [ dm.name ];
               prefix = [];
               kind = Headless;
               layout = plain;
               around = [ t ];
             }
             t nt)
    | None, T.Tables { elements; _ }, node -> (
        match W.elements_of node with
        | Some news ->
            edit_elements c (w.keys @ [ dm.name ]) elements news;
            Kept
        | None -> again ())
    | None, (T.Table _ | T.Scalar _ | T.Array _ | T.Unheld _), _ -> again ()

(* An array of tables, element by element: those both have compared, an
   element the value adds after the last, one it no longer has removed. *)
and edit_elements c keys docs news =
  let rec go docs news =
    match (docs, news) with
    | d :: docs, n :: news ->
        (if not (W.same (T.value (T.Table d)) (W.to_value (W.Table n))) then
           match table c (section_where c.s ~keys d) d n with
           | Members | Empty -> ());
        go docs news
    | docs, [] -> List.iter (remove_table c) docs
    | [], _ -> ()
  in
  go docs news;
  let held = List.length docs and wanted = List.length news in
  if wanted > held then
    let extra = List.filteri (fun i _ -> i >= held) news in
    sections c
      { keys; prefix = []; kind = Headless; layout = plain; around = docs }
      (fun b -> W.tables_at b keys extra)

(* ------------------------------------------------------------------ *)
(* The text *)

let rank = function Bare -> 0 | Line -> 1 | Section -> 2

let apply ~nl s edits =
  let edits =
    List.stable_sort
      (fun a b ->
        match Int.compare a.start b.start with
        | 0 -> (
            match Int.compare a.stop b.stop with
            | 0 -> Int.compare (rank a.lead) (rank b.lead)
            | n -> n)
        | n -> n)
      (List.rev edits)
  in
  let b = Buffer.create (String.length s + 256) in
  let ends_line () =
    Buffer.length b = 0 || Char.equal (Buffer.nth b (Buffer.length b - 1)) '\n'
  in
  (* A blank line last: the text ends with two line ends, the last [nl]. *)
  let ends_blank () =
    let n = Buffer.length b and l = String.length nl in
    n >= 2 * l
    && String.equal (Buffer.sub b (n - (2 * l)) l) nl
    && String.equal (Buffer.sub b (n - l) l) nl
  in
  let lead = function
    | Bare -> ()
    | Line -> if not (ends_line ()) then Buffer.add_string b nl
    | Section ->
        if Buffer.length b > 0 then (
          if not (ends_line ()) then Buffer.add_string b nl;
          if not (ends_blank ()) then Buffer.add_string b nl)
  in
  let rec go cursor = function
    | [] ->
        Buffer.add_string b (String.sub s cursor (String.length s - cursor));
        Some (Buffer.contents b)
    | e :: rest ->
        if e.start < cursor then None
        else (
          Buffer.add_string b (String.sub s cursor (e.start - cursor));
          lead e.lead;
          Buffer.add_string b e.text;
          go e.stop rest)
  in
  go 0 edits

let newline_of s =
  match String.index_opt s '\n' with
  | Some i when i > 0 && Char.equal s.[i - 1] '\r' -> "\r\n"
  | Some _ | None -> "\n"

let run (doc : T.t) (n : W.table) =
  let c =
    { s = doc.text; nl = newline_of doc.text; edits = []; removed = [] }
  in
  match table c (section_where doc.text ~keys:[] doc.root) doc.root n with
  | Members | Empty -> apply ~nl:c.nl doc.text c.edits
