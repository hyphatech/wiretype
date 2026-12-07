(* TOML 1.1.0 (https://toml.io/en/v1.1.0) read in one pass, by its ABNF
   (toml.abnf at 1.1.0) and the rules its text adds: which tables a header,
   a dotted key and an inline table may define, and what may not be defined
   twice. The text is kept whole, so the document prints as it was read. *)

module P = Problem

type dated =
  | Date_time of Value.Date_time.t
  | Date of Value.Date.t
  | Time of Value.Time.t

type scalar =
  | Bool of bool
  | Int of int64
  | Float of float
  | String of string
  | Dated of dated

type table = { members : member list; at : int; given : given }

and given =
  | Root of { stop : int }
  | Header of { header : int; stop : int }
  | Element of { stop : int }
  | Implicit
  | Dotted
  | Inline of { stop : int }

and member = { name : string; key_at : int; value : node }

and node =
  | Scalar of { value : scalar; at : int; stop : int }
  | Array of { items : node list; at : int; stop : int }
  | Tables of { elements : table list; at : int }
  | Table of table
  | Unheld of { nearest : float; whole : bool; at : int; stop : int }

type unheld = Refused | Kept
type t = { text : string; root : table }

let default_depth = Encode.max_depth
let deepest = 10_000

(* Text that is not TOML: the one problem that ends reading. *)
exception Stop of P.t

(* A path is innermost first, as it is built; a problem's is from the root. *)
let problem ~from path code message =
  {
    P.at = List.rev path;
    place = Some { P.offset = from; line = 0; column = 0 };
    code;
    message;
  }

let syntax ~from path fmt =
  Printf.ksprintf
    (fun what ->
      raise
        (Stop (problem ~from path P.Syntax ("This is not TOML: " ^ what ^ "."))))
    fmt

(* ------------------------------------------------------------------ *)
(* Tables as they are built *)

(* How a table came to be, which decides what may add to it: a header may
   define a table only its own path made, once; a dotted key may add only to
   a table dotted keys made, or a header's path; an inline table, an array
   written whole and any other value are whole once written. *)
type origin =
  | Root  (** the document *)
  | Implicit  (** made as a step of a header's path *)
  | Header of int  (** given by its own header, its name at this byte *)
  | Dotted  (** made by a dotted key *)
  | Element  (** an element of an array of tables *)
  | Inline  (** an inline table *)

type building = {
  names : (string, slot) Hashtbl.t;
  mutable order : (string * int) list;
      (** reversed, each name with where it is first given *)
  mutable origin : origin;
  at : int;
  mutable stop : int;
      (** where its section ends -- the line of the next header, or the end of
          the text -- for the document, a header's table and an element; where
          its brace closes, for an inline table *)
}

and slot = Value of node | Sub of building | Elements of elements

(* An array of tables: its last element, which the lines below a header add
   to, the ones before it the last first, and how many there are, so an
   element's index is known without walking the rest. *)
and elements = {
  last : building;
  earlier : building list;
  count : int;
  first_at : int;
}

let building origin ~at =
  { names = Hashtbl.create 8; order = []; origin; at; stop = 0 }

let add b name ~at slot =
  Hashtbl.replace b.names name slot;
  b.order <- (name, at) :: b.order

let rec freeze b =
  {
    members =
      List.rev_map
        (fun (name, key_at) ->
          match Hashtbl.find_opt b.names name with
          | Some slot -> { name; key_at; value = frozen slot }
          (* Every name in [order] was added with its slot. *)
          | None -> assert false)
        b.order;
    at = b.at;
    given =
      (match b.origin with
      | Root -> Root { stop = b.stop }
      | Header header -> Header { header; stop = b.stop }
      | Element -> Element { stop = b.stop }
      | Implicit -> Implicit
      | Dotted -> Dotted
      | Inline -> Inline { stop = b.stop });
  }

(* An array of tables is where its first element's header is. *)
and frozen = function
  | Value node -> node
  | Sub b -> Table (freeze b)
  | Elements e ->
      Tables
        {
          elements = List.rev_map freeze (e.last :: e.earlier);
          at = e.first_at;
        }

(* ------------------------------------------------------------------ *)
(* The reader *)

type st = {
  s : string;
  len : int;
  mutable i : int;
  max_depth : int;
  max_problems : int option;  (** none: every problem *)
  unheld : unheld;
  mutable problems : P.t list;  (** reversed *)
  mutable listed : int;
}

(* One problem more than the limit, which it carries: parsing stops with
   those held. *)
exception Enough of int

let add_problem st p =
  (match st.max_problems with
  | Some most when st.listed >= most -> raise (Enough most)
  | Some _ | None -> ());
  st.problems <- p :: st.problems;
  st.listed <- st.listed + 1

(* Whether the byte [k] past the reader is [c]. *)
let next st k c =
  st.i + k < st.len && Char.equal (String.unsafe_get st.s (st.i + k)) c

let peek st = if st.i < st.len then Some (String.unsafe_get st.s st.i) else None

let report st ~from path message =
  add_problem st (problem ~from path P.Repeated_member message)

let found st =
  match peek st with
  | None -> "the end of the text"
  | Some '\n' -> "the end of the line"
  | Some '\r' when next st 1 '\n' -> "the end of the line"
  | Some c when Char.code c < 0x20 || Char.code c = 0x7f ->
      Printf.sprintf "the control character U+%04X" (Char.code c)
  | Some c when Char.code c >= 0x80 -> "a character outside ASCII"
  | Some c -> Printf.sprintf "'%c'" c

let expected st path what =
  syntax ~from:st.i path "%s was expected, and %s was found" what (found st)

let rec ws st =
  if next st 0 ' ' || next st 0 '\t' then (
    st.i <- st.i + 1;
    ws st)

(* A newline is LF or CR LF; a CR alone is no character of TOML. *)
let newline st =
  if next st 0 '\n' then (
    st.i <- st.i + 1;
    true)
  else if next st 0 '\r' && next st 1 '\n' then (
    st.i <- st.i + 2;
    true)
  else false

let control c = (Char.code c < 0x20 && c <> '\t') || Char.code c = 0x7f

(* A comment runs to the end of its line, and holds no control character
   but a tab. *)
let comment st path =
  if next st 0 '#' then (
    st.i <- st.i + 1;
    let rec go () =
      match peek st with
      | None | Some '\n' -> ()
      | Some '\r' when next st 1 '\n' -> ()
      | Some c when control c ->
          syntax ~from:st.i path
            "a comment holds no control character but a tab, and %s was found"
            (found st)
      | Some _ ->
          st.i <- st.i + 1;
          go ()
    in
    go ())

(* ws-comment-newline: what may come between the values of an array or an
   inline table. *)
let rec between st path =
  ws st;
  comment st path;
  if newline st then between st path

(* ------------------------------------------------------------------ *)
(* Strings *)

let hex c =
  match c with
  | '0' .. '9' -> Some (Char.code c - 48)
  | 'a' .. 'f' -> Some (Char.code c - 87)
  | 'A' .. 'F' -> Some (Char.code c - 55)
  | _ -> None

(* One escape, its letter at the reader: the escape codes must be Unicode
   scalar values. *)
let escape st path b =
  let from = st.i - 1 in
  let letter = String.unsafe_get st.s st.i in
  let code digits =
    let rec go k n =
      if k = digits then n
      else
        let d =
          if st.i + 1 + k < st.len then hex st.s.[st.i + 1 + k] else None
        in
        match d with
        | Some d -> go (k + 1) ((n * 16) + d)
        | None ->
            syntax ~from path "\\%c takes %d hexadecimal digits" letter digits
    in
    let n = go 0 0 in
    if Uchar.is_valid n then (
      Buffer.add_utf_8_uchar b (Uchar.of_int n);
      st.i <- st.i + 1 + digits)
    else syntax ~from path "U+%X is no Unicode scalar value" n
  in
  let one c =
    Buffer.add_char b c;
    st.i <- st.i + 1
  in
  match letter with
  | 'b' -> one '\b'
  | 't' -> one '\t'
  | 'n' -> one '\n'
  | 'f' -> one '\x0c'
  | 'r' -> one '\r'
  | 'e' -> one '\x1b'
  | '"' -> one '"'
  | '\\' -> one '\\'
  | 'x' -> code 2
  | 'u' -> code 4
  | 'U' -> code 8
  | _ -> syntax ~from path "a backslash begins no escape before %s" (found st)

let unclosed st ~from path =
  syntax ~from path "this string is not closed before %s" (found st)

(* basic-string, after its quote. *)
let basic st ~from path =
  let b = Buffer.create 16 in
  let rec go () =
    match peek st with
    | Some '"' -> st.i <- st.i + 1
    | Some '\\' when st.i + 1 < st.len ->
        st.i <- st.i + 1;
        escape st path b;
        go ()
    | None | Some ('\n' | '\r' | '\\') -> unclosed st ~from path
    | Some c when control c ->
        syntax ~from:st.i path
          "a control character must be escaped, as %s is not" (found st)
    | Some c ->
        Buffer.add_char b c;
        st.i <- st.i + 1;
        go ()
  in
  go ();
  Buffer.contents b

(* literal-string, after its apostrophe. *)
let literal st ~from path =
  let start = st.i in
  let rec go () =
    match peek st with
    | Some '\'' ->
        st.i <- st.i + 1;
        String.sub st.s start (st.i - 1 - start)
    | None | Some ('\n' | '\r') -> unclosed st ~from path
    | Some c when control c ->
        syntax ~from:st.i path "a literal string holds no %s" (found st)
    | Some _ ->
        st.i <- st.i + 1;
        go ()
  in
  go ()

(* The quotes at the reader in a multi-line string: three end it, and one or
   two more just inside are its own. *)
let closing st quote b =
  let rec run k = if next st k quote then run (k + 1) else k in
  let n = run 0 in
  if n < 3 then (
    Buffer.add_string b (String.make n quote);
    st.i <- st.i + n;
    false)
  else if n > 5 then
    syntax ~from:(st.i + 5) []
      "three %c end a multi-line string, and %d are here" quote n
  else (
    Buffer.add_string b (String.make (n - 3) quote);
    st.i <- st.i + n;
    true)

(* A backslash last on its line, the reader past it, trims every space and
   newline after it. *)
let trimmed st =
  let save = st.i in
  ws st;
  if newline st then (
    let rec more () =
      ws st;
      if newline st then more ()
    in
    more ();
    true)
  else (
    st.i <- save;
    false)

(* A newline in a multi-line string is read as LF, CR LF too, so a document
   reads alike whatever ends its lines. *)
let multiline st ~from path quote =
  let b = Buffer.create 64 in
  st.i <- st.i + 3;
  let (_ : bool) = newline st in
  let rec go () =
    match peek st with
    | Some c when Char.equal c quote -> if not (closing st quote b) then go ()
    | Some '\\' when Char.equal quote '"' && st.i + 1 < st.len ->
        st.i <- st.i + 1;
        if not (trimmed st) then escape st path b;
        go ()
    | Some '\n' ->
        Buffer.add_char b '\n';
        st.i <- st.i + 1;
        go ()
    | Some '\r' when next st 1 '\n' ->
        Buffer.add_char b '\n';
        st.i <- st.i + 2;
        go ()
    | None -> unclosed st ~from path
    | Some c when control c ->
        syntax ~from:st.i path "a multi-line string holds no %s%s" (found st)
          (if Char.equal quote '"' then " unescaped" else "")
    | Some c ->
        Buffer.add_char b c;
        st.i <- st.i + 1;
        go ()
  in
  go ();
  Buffer.contents b

let three st c = next st 0 c && next st 1 c && next st 2 c

let string st path =
  let from = st.i in
  if three st '"' then multiline st ~from path '"'
  else if three st '\'' then multiline st ~from path '\''
  else if next st 0 '"' then (
    st.i <- st.i + 1;
    basic st ~from path)
  else (
    st.i <- st.i + 1;
    literal st ~from path)

(* ------------------------------------------------------------------ *)
(* Keys *)

let bare_char = function
  | 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '-' | '_' -> true
  | _ -> false

(* simple-key: a bare key, or a quoted one on one line. *)
let simple_key st path =
  let from = st.i in
  match peek st with
  | Some ('"' | '\'') ->
      if three st '"' || three st '\'' then
        syntax ~from path "a key is never a multi-line string";
      (string st path, from)
  | Some c when bare_char c ->
      while match peek st with Some c -> bare_char c | None -> false do
        st.i <- st.i + 1
      done;
      (String.sub st.s from (st.i - from), from)
  | _ -> expected st path "a key"

(* key: its parts, each with where it starts. *)
let key st path =
  let rec more parts =
    let save = st.i in
    ws st;
    if next st 0 '.' then (
      st.i <- st.i + 1;
      ws st;
      more (simple_key st path :: parts))
    else (
      st.i <- save;
      List.rev parts)
  in
  more [ simple_key st path ]

(* ------------------------------------------------------------------ *)
(* Numbers, booleans, dates and times: a run of the characters they are
   spelt with, read by its grammar. *)

let token_char = function
  | 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '_' | '-' | '+' | '.' | ':' -> true
  | _ -> false

let digit c = c >= '0' && c <= '9'

(* DIGIT *( DIGIT / underscore DIGIT ) from [i] to [j], in a base: every
   underscore between two digits. *)
let digits ~valid s i j =
  j > i
  && j <= String.length s
  && valid s.[i]
  && valid s.[j - 1]
  &&
  let ok = ref true in
  for k = i to j - 1 do
    match s.[k] with
    | '_' -> if not (valid s.[k - 1] && valid s.[k + 1]) then ok := false
    | c -> if not (valid c) then ok := false
  done;
  !ok

(* A number past what holds it: an integer past 64 bits, which TOML says is
   an error, or a float past a double. [scalar] refuses it, or keeps it. *)
exception Past of { nearest : float; whole : bool }

let unheld ~nearest ~whole =
  let negative = Float.sign_bit nearest in
  ( (if negative then P.Too_small else P.Too_large),
    if whole then Sentence.past_type ~negative Int64
    else Sentence.too_large_to_read )

let refuse_unheld st ~from path ~nearest ~whole =
  let code, message = unheld ~nearest ~whole in
  add_problem st (problem ~from path code message)

let integer text =
  let len = String.length text in
  let in_base base valid =
    if not (digits ~valid text 2 len) then None
    else
      let limit d = Int64.(div (sub max_int (of_int d)) (of_int base)) in
      let rec go k n =
        if k = len then Some n
        else
          match hex text.[k] with
          | None -> go (k + 1) n
          | Some d when Int64.compare n (limit d) > 0 ->
              (* No sign is allowed before a base, so it is above. *)
              let nearest =
                String.fold_left
                  (fun f c ->
                    match hex c with
                    | Some d -> (f *. Float.of_int base) +. Float.of_int d
                    | None -> f)
                  0.
                  (String.sub text 2 (len - 2))
              in
              raise (Past { nearest; whole = true })
          | Some d -> go (k + 1) Int64.(add (mul n (of_int base)) (of_int d))
      in
      go 2 0L
  in
  let prefix =
    if len > 2 && Char.equal text.[0] '0' then Some text.[1] else None
  in
  match prefix with
  | Some 'x' -> in_base 16 (fun c -> Option.is_some (hex c))
  | Some 'o' -> in_base 8 (fun c -> c >= '0' && c <= '7')
  | Some 'b' -> in_base 2 (fun c -> c = '0' || c = '1')
  | _ -> (
      let negative = Char.equal text.[0] '-' in
      let start = if negative || Char.equal text.[0] '+' then 1 else 0 in
      let zero = len - start = 1 && Char.equal text.[start] '0' in
      if
        not
          (zero
          || start < len
             && (not (Char.equal text.[start] '0'))
             && digits ~valid:digit text start len)
      then None
      else
        let plain =
          String.concat ""
            (String.split_on_char '_' (String.sub text start (len - start)))
        in
        match Int64.of_string_opt ((if negative then "-" else "") ^ plain) with
        | Some n -> Some n
        | None ->
            let nearest = float_of_string plain in
            raise
              (Past
                 {
                   nearest = (if negative then -.nearest else nearest);
                   whole = true;
                 }))

(* float: a decimal integer part, then a fraction, an exponent or both. *)
let float text =
  let len = String.length text in
  let start =
    if len > 0 && (Char.equal text.[0] '+' || Char.equal text.[0] '-') then 1
    else 0
  in
  let first c stop =
    match String.index_from_opt text start c with
    | Some k when k < stop -> k
    | Some _ | None -> stop
  in
  let e = Int.min (first 'e' len) (first 'E' len) in
  let dot = first '.' e in
  let whole =
    (dot - start = 1 && Char.equal text.[start] '0')
    || dot > start
       && (not (Char.equal text.[start] '0'))
       && digits ~valid:digit text start dot
  in
  let fraction = dot = e || digits ~valid:digit text (dot + 1) e in
  let exponent =
    e = len
    ||
    let sign =
      e + 1 < len && (Char.equal text.[e + 1] '+' || Char.equal text.[e + 1] '-')
    in
    digits ~valid:digit text (if sign then e + 2 else e + 1) len
  in
  if (dot = len && e = len) || not (whole && fraction && exponent) then None
  else
    match
      float_of_string_opt (String.concat "" (String.split_on_char '_' text))
    with
    | Some f when Float.is_finite f -> Some f
    | Some f -> raise (Past { nearest = f; whole = false })
    | None -> None

(* RFC 3339's full-date and partial-time, as TOML has them: the seconds may
   be left out, and a fraction past the nanosecond is dropped, not rounded,
   as TOML asks of a reader that holds less than it is given. *)
let two s i =
  if i + 2 <= String.length s && digit s.[i] && digit s.[i + 1] then
    Some (((Char.code s.[i] - 48) * 10) + Char.code s.[i + 1] - 48)
  else None

let no_value ~from path text = syntax ~from path "%s is no value" text

let date ~from path text =
  match (two text 0, two text 2, two text 5, two text 8) with
  | Some century, Some year, Some month, Some day
    when String.length text = 10
         && Char.equal text.[4] '-'
         && Char.equal text.[7] '-' -> (
      match Value.Date.v ~year:((century * 100) + year) ~month ~day with
      | Some d -> d
      | None -> syntax ~from path "%s is no date the calendar has" text)
  | _ -> no_value ~from path text

(* The time at the start of [text], and where it ends. *)
let time ~from path whole text =
  let len = String.length text in
  match (two text 0, two text 3) with
  | Some hour, Some minute when len >= 5 && Char.equal text.[2] ':' -> (
      let second, stop =
        if len >= 6 && Char.equal text.[5] ':' then
          match two text 6 with
          | Some s -> (s, 8)
          | None -> no_value ~from path whole
        else (0, 5)
      in
      let nanosecond, stop =
        if stop = 8 && stop < len && Char.equal text.[stop] '.' then (
          let k = ref (stop + 1) in
          while !k < len && digit text.[!k] do
            incr k
          done;
          if !k = stop + 1 then no_value ~from path whole;
          let kept = Int.min 9 (!k - stop - 1) in
          let n = ref 0 in
          for d = 0 to 8 do
            n :=
              (!n * 10)
              + if d < kept then Char.code text.[stop + 1 + d] - 48 else 0
          done;
          (!n, !k))
        else (0, stop)
      in
      match Value.Time.v ~hour ~minute ~second ~nanosecond with
      | Some t -> (t, stop)
      | None -> syntax ~from path "%s is no time a clock shows" whole)
  | _ -> no_value ~from path whole

(* time-offset: Z, or a sign, hours and minutes. *)
let offset ~from path whole rest stop =
  let r = String.length rest in
  if stop = r then None
  else
    match rest.[stop] with
    | ('Z' | 'z') when stop + 1 = r -> Some 0
    | ('+' | '-') as sign when stop + 6 = r && Char.equal rest.[stop + 3] ':'
      -> (
        match (two rest (stop + 1), two rest (stop + 4)) with
        | Some h, Some m when h <= 23 && m <= 59 ->
            let minutes = (h * 60) + m in
            Some (if Char.equal sign '-' then -minutes else minutes)
        | _ -> syntax ~from path "%s has no offset from UTC there is" whole)
    | _ -> no_value ~from path whole

let date_time ~from path text =
  let len = String.length text in
  if len >= 3 && Char.equal text.[2] ':' then
    let t, stop = time ~from path text text in
    if stop = len then Time t else no_value ~from path text
  else if len = 10 then Date (date ~from path text)
  else if
    len > 11
    && (Char.equal text.[10] 'T'
       || Char.equal text.[10] 't'
       || Char.equal text.[10] ' ')
  then
    let d = date ~from path (String.sub text 0 10) in
    let rest = String.sub text 11 (len - 11) in
    let t, stop = time ~from path text rest in
    match
      Value.Date_time.v ~date:d ~time:t
        ~offset_minutes:(offset ~from path text rest stop)
    with
    | Some dt -> Date_time dt
    (* An offset is read within 23 hours 59 above. *)
    | None -> assert false
  else no_value ~from path text

let dated text =
  match date_time ~from:0 [] text with v -> Some v | exception Stop _ -> None

let looks_dated text =
  String.contains text ':'
  || (String.length text >= 10 && digit text.[0] && Char.equal text.[4] '-')

let scalar st path =
  let from = st.i in
  let run () =
    while match peek st with Some c -> token_char c | None -> false do
      st.i <- st.i + 1
    done
  in
  run ();
  (* A date and its time may be parted by a space. *)
  if
    st.i - from = 10
    && Char.equal st.s.[from + 4] '-'
    && next st 0 ' '
    && st.i + 3 < st.len
    && digit st.s.[st.i + 1]
    && digit st.s.[st.i + 2]
    && next st 3 ':'
  then (
    st.i <- st.i + 1;
    run ());
  let text = String.sub st.s from (st.i - from) in
  if String.equal text "" then expected st path "a value";
  let value () =
    match text with
    | "true" -> Bool true
    | "false" -> Bool false
    | "inf" | "+inf" -> Float Float.infinity
    | "-inf" -> Float Float.neg_infinity
    | "nan" | "+nan" | "-nan" -> Float Float.nan
    | _ when looks_dated text -> Dated (date_time ~from path text)
    | _ -> (
        match integer text with
        | Some n -> Int n
        | None -> (
            match float text with
            | Some f -> Float f
            | None -> no_value ~from path text))
  in
  match value () with
  | value -> Scalar { value; at = from; stop = st.i }
  | exception Past { nearest; whole } ->
      (match st.unheld with
      | Refused -> refuse_unheld st ~from path ~nearest ~whole
      | Kept -> ());
      Unheld { nearest; whole; at = from; stop = st.i }

(* ------------------------------------------------------------------ *)
(* Values, and what a key defines *)

(* A table or an array is entered at the depth JSON's reader enters the
   object or the list it is: the document at 0, each table or array inside
   one level more, whether a header, a dotted key or brackets make it. Past the limit, its
   path is cut as JSON's reader cuts it, so the two say a depth alike. *)
let enter st ~from path depth =
  if depth >= st.max_depth then
    let path, message = Sentence.too_deep ~max_depth:st.max_depth path in
    raise (Stop (problem ~from path P.Too_deep message))

let whole st ~from here = function
  | Value (Table _) ->
      report st ~from here "This inline table is whole, and cannot be added to."
  | Value (Array _) ->
      report st ~from here
        "This array is written whole, and cannot be added to."
  | Value (Scalar _ | Tables _ | Unheld _) | Sub _ | Elements _ ->
      report st ~from here "This is a value, and cannot be a table too."

let rec read_value st path depth =
  match peek st with
  | Some ('"' | '\'') ->
      let at = st.i in
      let value = String (string st path) in
      Scalar { value; at; stop = st.i }
  | Some '[' -> array st path depth
  | Some '{' -> inline_table st path depth
  | Some c when token_char c -> scalar st path
  | Some _ | None -> expected st path "a value"

and array st path depth =
  enter st ~from:st.i path depth;
  let at = st.i in
  st.i <- st.i + 1;
  let rec items acc k =
    between st path;
    if next st 0 ']' then (
      st.i <- st.i + 1;
      List.rev acc)
    else
      let v = read_value st (P.Index k :: path) (depth + 1) in
      between st path;
      if next st 0 ',' then (
        st.i <- st.i + 1;
        items (v :: acc) (k + 1))
      else if next st 0 ']' then (
        st.i <- st.i + 1;
        List.rev (v :: acc))
      else expected st path "',' or ']'"
  in
  let items = items [] 0 in
  Array { items; at; stop = st.i }

and inline_table st path depth =
  enter st ~from:st.i path depth;
  let b = building Inline ~at:st.i in
  st.i <- st.i + 1;
  let rec members () =
    between st path;
    if next st 0 '}' then st.i <- st.i + 1
    else (
      keyval st b path depth;
      between st path;
      if next st 0 ',' then (
        st.i <- st.i + 1;
        members ())
      else if next st 0 '}' then st.i <- st.i + 1
      else expected st path "',' or '}'")
  in
  members ();
  b.stop <- st.i;
  Table (freeze b)

(* keyval: a key, '=', and its value, defined in [b], a table [depth] deep:
   each part of a dotted key is a table a level deeper, and the value one
   below the last. The tables are entered before the value is read, as JSON's
   reader enters each object before what is inside it. *)
and keyval st b path depth =
  let parts = key st path in
  ws st;
  if not (next st 0 '=') then expected st path "'='";
  st.i <- st.i + 1;
  ws st;
  let rec tables here depth = function
    | [] -> here
    | [ (name, _) ] -> P.Member name :: here
    | (name, from) :: rest ->
        let here = P.Member name :: here in
        enter st ~from here (depth + 1);
        tables here (depth + 1) rest
  in
  let here = tables path depth parts in
  define st b path depth parts (read_value st here (depth + List.length parts))

and define st b path depth parts v =
  match parts with
  | [] -> ()
  | [ (name, from) ] ->
      if Hashtbl.mem b.names name then
        report st ~from (P.Member name :: path)
          "This key is given more than once."
      else add b name ~at:from (Value v)
  | (name, from) :: rest -> (
      let here = P.Member name :: path in
      match Hashtbl.find_opt b.names name with
      | None ->
          let sub = building Dotted ~at:from in
          add b name ~at:from (Sub sub);
          define st sub here (depth + 1) rest v
      | Some (Sub ({ origin = Dotted; _ } as sub)) ->
          define st sub here (depth + 1) rest v
      | Some (Sub ({ origin = Implicit; _ } as sub)) ->
          sub.origin <- Dotted;
          define st sub here (depth + 1) rest v
      | Some (Sub { origin = Header _ | Element | Root | Inline; _ }) ->
          report st ~from here
            "This table has a header of its own, and cannot be added to by a \
             dotted key."
      | Some (Elements _) ->
          report st ~from here
            "This is an array of tables, and cannot be added to by a dotted \
             key."
      | Some (Value _ as slot) -> whole st ~from here slot)

(* table: a header, and the table its key names, where the lines below it
   are defined; when the header is refused, a table nothing holds, so the
   lines below it are still read and their problems found. *)
let header st root =
  let array = next st 1 '[' in
  st.i <- (st.i + if array then 2 else 1);
  ws st;
  let parts = key st [] in
  ws st;
  if array then (
    if not (next st 0 ']' && next st 1 ']') then expected st [] "']]'";
    st.i <- st.i + 2)
  else (
    if not (next st 0 ']') then expected st [] "']'";
    st.i <- st.i + 1);
  let detached () = (building (Header 0) ~at:0, []) in
  (* [deep] is the length of [here], carried rather than counted at each
     part. *)
  let rec walk b path deep = function
    | [] -> detached ()
    | [ (name, from) ] -> (
        let here = P.Member name :: path in
        enter st ~from here deep;
        if array then enter st ~from (P.Index 0 :: here) (deep + 1);
        match (Hashtbl.find_opt b.names name, array) with
        | None, false ->
            let sub = building (Header from) ~at:from in
            add b name ~at:from (Sub sub);
            (sub, here)
        | None, true ->
            let element = building Element ~at:from in
            add b name ~at:from
              (Elements
                 { last = element; earlier = []; count = 1; first_at = from });
            (element, P.Index 0 :: here)
        | Some (Sub ({ origin = Implicit; _ } as sub)), false ->
            sub.origin <- Header from;
            (sub, here)
        | Some (Sub { origin = Header _ | Element | Root | Inline; _ }), false
          ->
            report st ~from here "This table is given more than once.";
            detached ()
        | Some (Sub { origin = Dotted; _ }), false ->
            report st ~from here
              "This table is given by dotted keys, and cannot have a header \
               too.";
            detached ()
        | Some (Elements _), false ->
            report st ~from here
              "This is an array of tables, and cannot be a table too.";
            detached ()
        | Some (Elements e), true ->
            let element = building Element ~at:from in
            Hashtbl.replace b.names name
              (Elements
                 {
                   e with
                   last = element;
                   earlier = e.last :: e.earlier;
                   count = e.count + 1;
                 });
            (element, P.Index e.count :: here)
        | Some (Sub _), true ->
            report st ~from here
              "This is a table, and cannot be an array of tables too.";
            detached ()
        | Some (Value _ as slot), (false | true) ->
            whole st ~from here slot;
            detached ())
    | (name, from) :: rest -> (
        let here = P.Member name :: path in
        enter st ~from here deep;
        match Hashtbl.find_opt b.names name with
        | None ->
            let sub = building Implicit ~at:from in
            add b name ~at:from (Sub sub);
            walk sub here (deep + 1) rest
        | Some (Sub sub) -> walk sub here (deep + 1) rest
        | Some (Elements e) ->
            let element = P.Index (e.count - 1) :: here in
            enter st ~from element (deep + 1);
            walk e.last element (deep + 2) rest
        | Some (Value _ as slot) ->
            whole st ~from here slot;
            detached ())
  in
  walk root [] 1 parts

(* toml: expression *( newline expression ) *)
let document st =
  enter st ~from:0 [] 0;
  let root = building Root ~at:0 in
  (* The table whose section the reader is in, which the next header ends. *)
  let section = ref root in
  let rec lines (table, path) =
    let line = st.i in
    ws st;
    let table, path =
      match peek st with
      | Some '[' ->
          !section.stop <- line;
          let table, path = header st root in
          section := table;
          (table, path)
      | Some ('#' | '\n') | None -> (table, path)
      | Some '\r' when next st 1 '\n' -> (table, path)
      | Some _ ->
          keyval st table path (List.length path);
          (table, path)
    in
    ws st;
    comment st path;
    if newline st then lines (table, path)
    else if st.i < st.len then expected st path "a new line"
  in
  lines (root, []);
  !section.stop <- st.len;
  root

(* The first byte of [s] that is not UTF-8, if any. *)
let not_utf_8 s =
  let len = String.length s in
  let rec go i =
    if i >= len then None
    else
      let d = String.get_utf_8_uchar s i in
      if Uchar.utf_decode_is_valid d then go (i + Uchar.utf_decode_length d)
      else Some i
  in
  go 0

let parse ?(max_depth = default_depth) ?max_problems ~unheld s =
  let st =
    {
      s;
      len = String.length s;
      i = 0;
      max_depth = Int.max 0 (Int.min max_depth deepest);
      max_problems = Option.map (Int.max 0) max_problems;
      unheld;
      problems = [];
      listed = 0;
    }
  in
  let read =
    match not_utf_8 s with
    | Some from ->
        Error [ problem ~from [] P.Syntax "This is not TOML: it is not UTF-8." ]
    | None -> (
        match document st with
        | root -> (
            match st.problems with
            | [] -> Ok { text = s; root = freeze root }
            | problems -> Error (List.rev problems))
        | exception Stop p -> Error [ p ]
        | exception Enough most ->
            let message = Sentence.too_many_problems ~max_problems:most in
            Error
              (List.rev
                 ({
                    P.at = [];
                    place = None;
                    code = P.Too_many_problems;
                    message;
                  }
                 :: st.problems)))
  in
  Result.map_error (Place.locate s) read

let scalar : scalar -> Value.t = function
  | Bool b -> Bool b
  | Int n -> Int n
  | Float f -> Number f
  | String s -> String s
  | Dated (Date_time d) -> Date_time d
  | Dated (Date d) -> Date d
  | Dated (Time t) -> Time t

let rec value = function
  | Scalar { value; _ } -> scalar value
  | Unheld { nearest; _ } -> Number nearest
  | Array { items; _ } -> Value.Array (List.map value items)
  | Tables { elements; _ } ->
      Value.Array (List.map (fun t -> value (Table t)) elements)
  | Table t ->
      Value.Object (List.map (fun m -> (m.name, value m.value)) t.members)
