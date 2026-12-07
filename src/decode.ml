(* Reading a document by its description, in one pass and with no tree: the
   text is read with the description in hand and the value built as it goes.
   A value of the wrong sort is skipped -- the lexer reads past any
   well-formed value -- and its problem recorded where it is, so a document
   answers every problem it has; a document that is not JSON, or nested past
   the limit, is that one problem alone, since what was found before it
   depends on how far one pass had read: a union reads none of its members
   until its object has ended.

   A union's members are read in two passes, because its tag may come after
   the members it decides: the first finds where each member's value starts,
   and the second reads each from there once the tag has chosen a case. The
   first pass remembers where each object and list it went through ends, so
   a union inside one finds its own members without going through them
   again, and a document is gone through a few times however deep its
   unions nest, never once per union around it. *)

module S = Shape
module P = Problem
module Names = Set.Make (String)

type st = {
  s : string;
  len : int;
  mutable i : int;
  mutable problems : P.t list;  (** newest first *)
  mutable listed : int;
      (** how many problems are held: in [problems], and any set aside *)
  max_depth : int;
  max_problems : int;
  text : bool;
      (** what is read is one text a URL or a header carried, so its sort is no
          part of what a reader is told *)
  placed : bool;
      (** whether a problem is given its place: not where the text was made from
          a value, or is one text, where a place would point into what the
          reader never wrote *)
  ends : string;
      (** what the end of what is read is called: the text's, or a line's of
          JSON Lines, after which the text goes on *)
  skipped : (int, int * P.t list) Hashtbl.t;
      (** each object and list a union's first pass went through, by where it
          starts: where it ends, and the problems found inside, newest first *)
}

(* Raised with the problem that ends reading, and caught in [run]: it never
   leaves this module. *)
exception Stop of P.t

(* Raised where one problem more than the limit is found: reading stops with
   the problems held, and [run] says there were more. *)
exception Enough

type path = P.segment list (* innermost first *)

(* A problem's place is its byte until reading ends, and [locate] counts its
   line and column then, once, for the problems there are: a document that
   reads costs nothing for it. *)
let problem st ~from path code message =
  {
    P.at = List.rev path;
    place =
      (if st.placed then Some { P.offset = from; line = 0; column = 0 }
       else None);
    code;
    message;
  }

let add st p =
  if st.listed >= st.max_problems then raise Enough;
  st.problems <- p :: st.problems;
  st.listed <- st.listed + 1

let report st ~from (path : path) code message =
  add st (problem st ~from path code message)

let fatal st ~from path code message =
  raise (Stop (problem st ~from path code message))

let at_end st = st.i >= st.len

(* A NUL byte where a structural character is expected is refused whatever
   it is taken for, so it stands for the end of the text. *)
let[@inline] peek st = if st.i < st.len then st.s.[st.i] else '\000'

let found st =
  if at_end st then st.ends
  else
    match peek st with
    | c when Char.code c < 0x20 || Char.code c >= 0x7F ->
        Printf.sprintf "the byte 0x%02X" (Char.code c)
    | c -> Printf.sprintf "'%c'" c

let syntax st path what =
  fatal st ~from:st.i path P.Syntax
    (Printf.sprintf
       "This is not JSON: %s was expected at byte %d, and %s was found." what
       st.i (found st))

let rec spaces st =
  if st.i < st.len then
    match st.s.[st.i] with
    | ' ' | '\t' | '\n' | '\r' ->
        st.i <- st.i + 1;
        spaces st
    | _ -> ()

(* Asked before every token, and a minified document has none: the first
   byte is looked at where it is asked. *)
let[@inline] ws st =
  if st.i < st.len then
    match String.unsafe_get st.s st.i with
    | ' ' | '\t' | '\n' | '\r' -> spaces st
    | _ -> ()

let literal st path word =
  let n = String.length word in
  let rec matches k =
    k = n || (Char.equal st.s.[st.i + k] word.[k] && matches (k + 1))
  in
  if st.i + n <= st.len && matches 0 then st.i <- st.i + n
  else syntax st path ("'" ^ word ^ "'")

let enter st path depth =
  if depth >= st.max_depth then
    let path, message = Sentence.too_deep ~max_depth:st.max_depth path in
    fatal st ~from:st.i path P.Too_deep message

(* ------------------------------------------------------------------ *)
(* Strings *)

(* One character of UTF-8 at [st.i], which is at least 0x80, as RFC 3629
   has it: no overlong form, no surrogate, nothing past U+10FFFF. *)
let utf8 st path =
  let i = st.i in
  let byte k = if i + k < st.len then Char.code st.s.[i + k] else -1 in
  let cont k =
    let c = byte k in
    c >= 0x80 && c <= 0xBF
  in
  let between k lo hi =
    let c = byte k in
    c >= lo && c <= hi
  in
  let b0 = byte 0 in
  let n =
    if b0 >= 0xC2 && b0 <= 0xDF && cont 1 then 2
    else if b0 = 0xE0 && between 1 0xA0 0xBF && cont 2 then 3
    else if
      ((b0 >= 0xE1 && b0 <= 0xEC) || b0 = 0xEE || b0 = 0xEF) && cont 1 && cont 2
    then 3
    else if b0 = 0xED && between 1 0x80 0x9F && cont 2 then 3
    else if b0 = 0xF0 && between 1 0x90 0xBF && cont 2 && cont 3 then 4
    else if b0 >= 0xF1 && b0 <= 0xF3 && cont 1 && cont 2 && cont 3 then 4
    else if b0 = 0xF4 && between 1 0x80 0x8F && cont 2 && cont 3 then 4
    else 0
  in
  if n = 0 then syntax st path "text in UTF-8" else st.i <- i + n

let hex4 st path =
  let digit k =
    let c = st.s.[st.i + k] in
    match c with
    | '0' .. '9' -> Char.code c - 48
    | 'a' .. 'f' -> Char.code c - 87
    | 'A' .. 'F' -> Char.code c - 55
    | _ ->
        st.i <- st.i + k;
        syntax st path "a hexadecimal digit"
  in
  if st.i + 4 > st.len then syntax st path "four hexadecimal digits"
  else
    (* In order, so a bad digit is said at the first of them. *)
    let d0 = digit 0 in
    let d1 = digit 1 in
    let d2 = digit 2 in
    let d3 = digit 3 in
    st.i <- st.i + 4;
    (d0 lsl 12) lor (d1 lsl 8) lor (d2 lsl 4) lor d3

(* A string, at its opening quote. With [keep] it is built; without, it is
   only checked -- a value being skipped. Text with no escape is one copy. *)
(* A string's reading, its parts functions of their own and not closures,
   as they run for every string a document has. *)
let add_uchar ~keep b u = if keep then Buffer.add_utf_8_uchar b (Uchar.of_int u)

let escape st path ~keep b =
  let add_uchar = add_uchar ~keep in
  if at_end st then syntax st path "an escape"
  else
    let c = st.s.[st.i] in
    st.i <- st.i + 1;
    match c with
    | '"' -> add_uchar b 0x22
    | '\\' -> add_uchar b 0x5C
    | '/' -> add_uchar b 0x2F
    | 'b' -> add_uchar b 0x08
    | 'f' -> add_uchar b 0x0C
    | 'n' -> add_uchar b 0x0A
    | 'r' -> add_uchar b 0x0D
    | 't' -> add_uchar b 0x09
    | 'u' ->
        (* A surrogate out of its pair is said at its escape, its backslash
           two bytes before its digits. *)
        let escape = st.i - 2 in
        let u = hex4 st path in
        if u >= 0xD800 && u <= 0xDBFF then
          if
            st.i + 1 < st.len
            && Char.equal st.s.[st.i] '\\'
            && Char.equal st.s.[st.i + 1] 'u'
          then (
            let second = st.i in
            st.i <- st.i + 2;
            let lo = hex4 st path in
            if lo >= 0xDC00 && lo <= 0xDFFF then
              add_uchar b (0x10000 + ((u - 0xD800) lsl 10) + (lo - 0xDC00))
            else
              fatal st ~from:second path P.Syntax
                (Sentence.not_low_surrogate ~at:second lo))
          else syntax st path "a low surrogate after a high one"
        else if u >= 0xDC00 && u <= 0xDFFF then
          fatal st ~from:escape path P.Syntax
            (Sentence.lone_low_surrogate ~at:escape u)
        else add_uchar b u
    | _ ->
        st.i <- st.i - 1;
        syntax st path {|an escape: \" \\ \/ \b \f \n \r \t or \u|}

let rec escaped st path ~keep b =
  if at_end st then syntax st path "the '\"' that ends a string"
  else
    match st.s.[st.i] with
    | '"' ->
        st.i <- st.i + 1;
        if keep then Buffer.contents b else ""
    | '\\' ->
        st.i <- st.i + 1;
        escape st path ~keep b;
        escaped st path ~keep b
    | c when Char.code c < 0x20 ->
        syntax st path "an escape for a control character"
    | c when Char.code c < 0x80 ->
        if keep then Buffer.add_char b c;
        st.i <- st.i + 1;
        escaped st path ~keep b
    | _ ->
        let from = st.i in
        utf8 st path;
        if keep then Buffer.add_substring b st.s from (st.i - from);
        escaped st path ~keep b

let rec unescaped st path ~keep start =
  if at_end st then syntax st path "the '\"' that ends a string"
  else
    match st.s.[st.i] with
    | '"' ->
        let r = if keep then String.sub st.s start (st.i - start) else "" in
        st.i <- st.i + 1;
        r
    | '\\' ->
        let b = Buffer.create 64 in
        if keep then Buffer.add_substring b st.s start (st.i - start);
        escaped st path ~keep b
    | c when Char.code c < 0x20 ->
        syntax st path "an escape for a control character"
    | c when Char.code c < 0x80 ->
        st.i <- st.i + 1;
        unescaped st path ~keep start
    | _ ->
        utf8 st path;
        unescaped st path ~keep start

let json_string st path ~keep =
  st.i <- st.i + 1;
  unescaped st path ~keep st.i

(* ------------------------------------------------------------------ *)
(* Numbers *)

(* A number's text, RFC 8259 §6, and whether it is written as an integer --
   with no fraction and no exponent. The text is read by the description,
   so an integer is read from its digits and never through a double. *)
let[@inline] digit st =
  st.i < st.len && match st.s.[st.i] with '0' .. '9' -> true | _ -> false

let digits st path what =
  if not (digit st) then syntax st path what;
  while digit st do
    st.i <- st.i + 1
  done

(* Where the text and the number's end are what a reader needs, the number
   is stepped over and not copied out. *)
let number_end st path =
  if Char.equal (peek st) '-' then st.i <- st.i + 1;
  (match peek st with
  | '0' -> st.i <- st.i + 1
  | '1' .. '9' -> digits st path "a digit"
  | _ -> syntax st path "a digit");
  let integral = ref true in
  if Char.equal (peek st) '.' then (
    st.i <- st.i + 1;
    integral := false;
    digits st path "a digit after the decimal point");
  (match peek st with
  | 'e' | 'E' ->
      st.i <- st.i + 1;
      integral := false;
      (match peek st with '+' | '-' -> st.i <- st.i + 1 | _ -> ());
      digits st path "a digit of the exponent"
  | _ -> ());
  !integral

let number st path =
  let start = st.i in
  let integral = number_end st path in
  (String.sub st.s start (st.i - start), integral)

(* An integer of at most 18 characters, a sign among them, is below 10^18,
   which OCaml's 63 bits hold: its value is made from its digits as they
   stand. *)
let short_integer = 18

let rec decimal_digits s i ~stop n =
  if i = stop then n
  else
    decimal_digits s (i + 1) ~stop
      ((n * 10) + (Char.code (String.unsafe_get s i) - Char.code '0'))

let decimal s ~from ~stop =
  if Char.equal (String.unsafe_get s from) '-' then
    -decimal_digits s (from + 1) ~stop 0
  else decimal_digits s from ~stop 0

(* ------------------------------------------------------------------ *)
(* Skipping *)

(* The problems added to [problems] since it was [before]. *)
let[@tail_mod_cons] rec since before problems =
  match problems with
  | ps when ps == before -> []
  | p :: ps -> p :: since before ps
  | [] -> []

(* An object or a list gone through by [go]: [remember]ed where a union's
   first pass goes through it, and passed over where it was gone through
   before, what was found inside it said again. *)
let once ~remember st go =
  match Hashtbl.find_opt st.skipped st.i with
  | Some (stop, inside) ->
      st.i <- stop;
      List.iter (add st) (List.rev inside)
  | None ->
      let start = st.i and before = st.problems in
      go ();
      if remember then
        Hashtbl.replace st.skipped start (st.i, since before st.problems)

let rec skip ?(remember = false) st path depth =
  ws st;
  match peek st with
  | '{' ->
      once ~remember st @@ fun () ->
      enter st path depth;
      st.i <- st.i + 1;
      ws st;
      if Char.equal (peek st) '}' then st.i <- st.i + 1
      else
        let rec members names =
          ws st;
          if not (Char.equal (peek st) '"') then
            syntax st path "a member's name";
          let quote = st.i in
          let name = json_string st path ~keep:true in
          let at = P.Member name :: path in
          let names =
            if Names.mem name names then (
              report st ~from:quote at P.Repeated_member
                Sentence.repeated_member;
              names)
            else Names.add name names
          in
          ws st;
          if not (Char.equal (peek st) ':') then syntax st path "a ':'";
          st.i <- st.i + 1;
          skip ~remember st at (depth + 1);
          ws st;
          match peek st with
          | ',' ->
              st.i <- st.i + 1;
              members names
          | '}' -> st.i <- st.i + 1
          | _ -> syntax st path "a ',' or a '}'"
        in
        members Names.empty
  | '[' ->
      once ~remember st @@ fun () ->
      enter st path depth;
      st.i <- st.i + 1;
      ws st;
      if Char.equal (peek st) ']' then st.i <- st.i + 1
      else
        let rec items n =
          skip ~remember st (P.Index n :: path) (depth + 1);
          ws st;
          match peek st with
          | ',' ->
              st.i <- st.i + 1;
              items (n + 1)
          | ']' -> st.i <- st.i + 1
          | _ -> syntax st path "a ',' or a ']'"
        in
        items 0
  | '"' -> ignore (json_string st path ~keep:false : string)
  | 't' -> literal st path "true"
  | 'f' -> literal st path "false"
  | 'n' -> literal st path "null"
  | '-' | '0' .. '9' -> ignore (number st path : string * bool)
  | _ -> syntax st path "a value"

(* ------------------------------------------------------------------ *)
(* Any JSON *)

let rec json st path depth : Value.t =
  ws st;
  match peek st with
  | '{' ->
      enter st path depth;
      st.i <- st.i + 1;
      ws st;
      if Char.equal (peek st) '}' then (
        st.i <- st.i + 1;
        Value.Object [])
      else
        let rec members names acc =
          ws st;
          if not (Char.equal (peek st) '"') then
            syntax st path "a member's name";
          let quote = st.i in
          let name = json_string st path ~keep:true in
          let at = P.Member name :: path in
          ws st;
          if not (Char.equal (peek st) ':') then syntax st path "a ':'";
          st.i <- st.i + 1;
          let names, acc =
            if Names.mem name names then (
              report st ~from:quote at P.Repeated_member
                Sentence.repeated_member;
              skip st at (depth + 1);
              (names, acc))
            else
              let v = json st at (depth + 1) in
              (Names.add name names, (name, v) :: acc)
          in
          ws st;
          match peek st with
          | ',' ->
              st.i <- st.i + 1;
              members names acc
          | '}' ->
              st.i <- st.i + 1;
              Value.Object (List.rev acc)
          | _ -> syntax st path "a ',' or a '}'"
        in
        members Names.empty []
  | '[' ->
      enter st path depth;
      st.i <- st.i + 1;
      ws st;
      if Char.equal (peek st) ']' then (
        st.i <- st.i + 1;
        Value.Array [])
      else
        let rec items n acc =
          let v = json st (P.Index n :: path) (depth + 1) in
          ws st;
          match peek st with
          | ',' ->
              st.i <- st.i + 1;
              items (n + 1) (v :: acc)
          | ']' ->
              st.i <- st.i + 1;
              Value.Array (List.rev (v :: acc))
          | _ -> syntax st path "a ',' or a ']'"
        in
        items 0 []
  | '"' -> Value.String (json_string st path ~keep:true)
  | 't' ->
      literal st path "true";
      Value.Bool true
  | 'f' ->
      literal st path "false";
      Value.Bool false
  | 'n' ->
      literal st path "null";
      Value.Null
  | '-' | '0' .. '9' -> (
      let from = st.i in
      let text, integral = number st path in
      (* A whole number is read from its digits, so none is lost past 2^53;
         [-0] is a double's, which an integer would read as [0]. *)
      match
        if integral && not (String.equal text "-0") then
          Int64.of_string_opt text
        else None
      with
      | Some n -> Value.Int n
      | None ->
          let f = float_of_string text in
          if not (Float.is_finite f) then
            report st ~from path
              (if Float.sign_bit f then P.Too_small else P.Too_large)
              Sentence.too_large_to_read;
          Value.Number f)
  | _ -> syntax st path "a value"

(* Each level of nesting is a frame of the reader's own recursion, so no
   caller's limit is taken past one a stack holds wherever OCaml runs. A
   limit below none is none, as one past the ceiling is the ceiling, since
   reading runs on a request, where nothing raises: a limit that can mean
   nothing is taken as the nearest that does. *)
let max_depth_ceiling = 10_000

(* A body is answered to a client, which shows a person the first few of its
   problems, and to a log: a hundred is more than any form shows, and keeps
   the answer to a few kilobytes where a megabyte of wrong items would
   otherwise be a quarter of a million problems. *)
let default_max_problems = 100

let state ?(max_depth = Encode.max_depth) ?(max_problems = default_max_problems)
    s =
  {
    s;
    len = String.length s;
    i = 0;
    problems = [];
    listed = 0;
    max_depth = Int.max 0 (Int.min max_depth max_depth_ceiling);
    max_problems = Int.max 0 max_problems;
    text = false;
    placed = true;
    ends = "the end of the text";
    skipped = Hashtbl.create 0;
  }

(* A value as the JSON it is written as: a union's tag, compared with the
   one a document gives; an example; [Wiretype.to_value]. What [Encode]
   writes is UTF-8, has no member twice and nests no deeper than this
   reads, so its text is always read back, and a refusal here would be the
   two disagreeing: it is said as the value's, with what was refused. *)
let written shape v =
  match Encode.run shape v with
  | Error e -> Error e
  | Ok s -> (
      let st = state s in
      let unspellable problems =
        Error
          {
            Unwritable.at = [];
            code = Unwritable.Unspellable;
            message = P.list_to_string problems;
          }
      in
      match json st [] 0 with
      | v when List.is_empty st.problems -> Ok v
      | _ | (exception Enough) -> unspellable (List.rev st.problems)
      | exception Stop p -> unspellable [ p ])

(* ------------------------------------------------------------------ *)
(* Reading by a description *)

let sort_found st =
  match peek st with
  | '{' -> Sentence.sort Object
  | '[' -> Sentence.sort List
  | '"' -> Sentence.sort Text
  | 't' | 'f' -> Sentence.sort Bool
  | 'n' -> Sentence.sort Null
  | '-' | '0' .. '9' -> Sentence.sort Number
  | _ -> "something else"

let mismatch st path depth expected =
  report st ~from:st.i path P.Unexpected_type
    (if st.text then Sentence.must_be expected
     else Sentence.must_be_not expected ~found:(sort_found st));
  skip st path depth;
  None

(* Every bound a value breaks, each its own problem. *)
let checked st ~from path v = function
  | [] -> Some v
  | broken ->
      List.iter
        (fun (code, message) -> report st ~from path code message)
        broken;
      None

let past_type st ~from path negative holder =
  report st ~from path
    (if negative then P.Too_small else P.Too_large)
    (Sentence.past_type ~negative holder);
  None

(* Whether a number written with a fraction or an exponent is whole, read
   from its digits: every digit the exponent leaves after the decimal point
   is a zero. A double cannot say, since [1.0000000000000000001] rounds to
   [1.]. An exponent past nine digits is as good as infinite. *)
let whole text =
  let split c s =
    match String.index_opt s c with
    | Some i ->
        (String.sub s 0 i, String.sub s (i + 1) (String.length s - i - 1))
    | None -> (s, "")
  in
  let mantissa, exponent = split 'e' (String.lowercase_ascii text) in
  let integer, fraction = split '.' mantissa in
  let integer =
    if String.starts_with ~prefix:"-" integer then
      String.sub integer 1 (String.length integer - 1)
    else integer
  in
  let magnitude =
    String.fold_left
      (fun m c ->
        match c with
        | '0' .. '9' -> Int.min 1_000_000_000 ((m * 10) + Char.code c - 48)
        | _ -> m)
      0 exponent
  in
  let shift =
    if String.starts_with ~prefix:"-" exponent then -magnitude else magnitude
  in
  let digits = integer ^ fraction in
  let first = Int.max 0 (String.length integer + shift) in
  first >= String.length digits
  || String.for_all (Char.equal '0')
       (String.sub digits first (String.length digits - first))

let int_bounded st path (b : S.int_bounds) =
  let from = st.i in
  let integral = number_end st path in
  let n =
    if integral && st.i - from <= short_integer then
      Some (decimal st.s ~from ~stop:st.i)
    else
      let text = String.sub st.s from (st.i - from) in
      let negative = Char.equal text.[0] '-' in
      if integral then
        match int_of_string_opt text with
        | Some n -> Some n
        | None -> past_type st ~from path negative Int
      else if not (whole text) then (
        report st ~from path P.Unexpected_type Sentence.not_whole;
        None)
      else
        (* Below 2^53 a double holds every whole number, so the one it reads
           is the one written; from 2^53 it may be a neighbour. *)
        let f = float_of_string text in
        if Float.compare (Float.abs f) 0x1p53 >= 0 then
          past_type st ~from path negative Fraction
        else Some (Float.to_int f)
  in
  match n with
  | Some n -> checked st ~from path n (Bounds.int b n)
  | None -> None

let int64_bounded st path (b : S.int64_bounds) =
  let from = st.i in
  let text, integral = number st path in
  let negative = Char.equal text.[0] '-' in
  let n =
    if integral then
      match Int64.of_string_opt text with
      | Some n -> Some n
      | None -> past_type st ~from path negative Int64
    else if not (whole text) then (
      report st ~from path P.Unexpected_type Sentence.not_whole;
      None)
    else
      let f = float_of_string text in
      if Float.compare (Float.abs f) 0x1p53 >= 0 then
        past_type st ~from path negative Fraction
      else Some (Int64.of_float f)
  in
  match n with
  | Some n -> checked st ~from path n (Bounds.int64 b n)
  | None -> None

(* A whole double's decimal digits, exactly, from 2^53, where its spacing is
   2 or more: its 53-bit significand times a power of two, worked in limbs
   of nine digits, least first, by 29 doublings at a time, which an int
   holds; a few dozen steps for the largest double. *)
let exact_digits f =
  let base = 1_000_000_000 in
  let m, e = Float.frexp (Float.abs f) in
  let s = Float.to_int (Float.ldexp m 53) in
  let rec times limbs k =
    if k <= 0 then limbs
    else
      let n = Int.min k 29 in
      let carry, back =
        List.fold_left
          (fun (carry, back) l ->
            let v = (l lsl n) + carry in
            (v / base, (v mod base) :: back))
          (0, []) limbs
      in
      times (List.rev (if carry > 0 then carry :: back else back)) (k - n)
  in
  match List.rev (times [ s mod base; s / base ] (e - 53)) with
  | [] -> "0"
  | first :: rest ->
      String.concat ""
        (string_of_int first :: List.map (Printf.sprintf "%09d") rest)

(* Whether the digits of a whole number, as JSON writes one, are the double
   [f] exactly. *)
let exactly text f =
  Float.is_finite f
  &&
  let digits =
    if Char.equal text.[0] '-' then String.sub text 1 (String.length text - 1)
    else text
  in
  String.equal digits (exact_digits f)

let number_bounded st path (b : S.number_bounds) =
  let from = st.i in
  let text, integral = number st path in
  let f = float_of_string text in
  if integral && Float.compare (Float.abs f) 0x1p53 >= 0 && not (exactly text f)
  then past_type st ~from path (Char.equal text.[0] '-') Exactly
  else if not (Float.is_finite f) then
    past_type st ~from path (Char.equal text.[0] '-') Float
  else checked st ~from path f (Bounds.number b f)

let string_bounded st ~from path (l : S.length) s =
  checked st ~from path s (Bounds.length l s)

(* Where a member's value starts, from its name's quote: past the name,
   which a union's first pass read and found well formed, so its closing
   quote is there and an escape is never its last byte. A union keeps each
   member's quote alone, for its place, rather than two places a member. *)
let value_after st quote =
  let rec past_name s i =
    match String.unsafe_get s i with
    | '"' -> i + 1
    | '\\' -> past_name s (i + 2)
    | _ -> past_name s (i + 1)
  in
  st.i <- past_name st.s (quote + 1);
  ws st;
  st.i <- st.i + 1;
  ws st

type 'a slot = Unset | Failed | Got of 'a
type setter = unit -> unit

(* A member an object describes, for one reading of it: its value once
   read, and whether the document has named it yet -- which is how a member
   given twice is found without keeping every name. *)
type ('o, 'a) reading = {
  mem : ('o, 'a) S.mem;
  mutable seen : bool;
  mutable got : 'a slot;
}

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

(* A name as an object's reader finds it: one of its members, or a name it
   does not describe. *)
type named =
  | Described of member * member list
      (** and the members declared after it, where the next is looked for first
      *)
  | Unknown of string

(* Where a name with no escape and nothing past ASCII ends, at its closing
   quote; none where it has either. *)
let rec plain_name s i len =
  if i >= len then None
  else
    match String.unsafe_get s i with
    | '"' -> Some i
    | '\\' -> None
    | c when Char.code c < 0x20 || Char.code c >= 0x80 -> None
    | _ -> plain_name s (i + 1) len

let rec same_bytes s ~start name k len =
  k = len
  || Char.equal (String.unsafe_get s (start + k)) (String.unsafe_get name k)
     && same_bytes s ~start name (k + 1) len

let named_so m s ~start ~len =
  let name = name_of_member m in
  String.length name = len && same_bytes s ~start name 0 len

(* The members from the one whose name is the [len] bytes at [start],
   compared in place: functions of their own, not closures, as they run for
   every member a document has. *)
let rec described_by s ~start ~len = function
  | [] -> []
  | m :: rest as from ->
      if named_so m s ~start ~len then from else described_by s ~start ~len rest

(* What a union's tag decides, once the members are known: the case's
   setters, what its object does with a member neither describes, and what
   fills the union's slot when they have run. *)
type hook =
  from:int -> (string * int) list -> member list * S.unknown * (int -> unit)

(* The members of a row, in the order they were declared, before [acc]. *)
let rec declared : type o f. (o, f) row -> member list -> member list =
 fun row acc ->
  match row with
  | Build _ | Unread -> acc
  | Mem (prev, r) -> declared prev (Member r :: acc)
  | Cases (prev, _) -> declared prev acc

let rec value : type a. st -> path -> int -> a S.t -> a option =
 fun st path depth shape -> described st path depth 0 shape

(* [selves] is how many descriptions of themselves have been gone through
   since a value was last begun. They are counted rather than flagged: the
   deriver writes an option of a type of the same recursive group as two of
   them with nothing read between. *)
and described : type a. st -> path -> int -> int -> a S.t -> a option =
 fun st path depth selves shape ->
  ws st;
  match shape with
  | S.Null v ->
      if Char.equal (peek st) 'n' then (
        literal st path "null";
        Some v)
      else mismatch st path depth (Sentence.sort Null)
  | S.Bool -> (
      match peek st with
      | 't' ->
          literal st path "true";
          Some true
      | 'f' ->
          literal st path "false";
          Some false
      | _ -> mismatch st path depth (Sentence.sort Bool))
  | S.Int b -> (
      match peek st with
      | '-' | '0' .. '9' -> int_bounded st path b
      | _ -> mismatch st path depth (Sentence.sort Whole))
  | S.Int64 b -> (
      match peek st with
      | '-' | '0' .. '9' -> int64_bounded st path b
      | _ -> mismatch st path depth (Sentence.sort Whole))
  | S.Number b -> (
      match peek st with
      | '-' | '0' .. '9' -> number_bounded st path b
      | _ -> mismatch st path depth (Sentence.sort Number))
  | S.String l ->
      if Char.equal (peek st) '"' then
        let from = st.i in
        string_bounded st ~from path l (json_string st path ~keep:true)
      else mismatch st path depth (Sentence.sort Text)
  | S.Enum (_, e) ->
      let words () = List.map (fun (w, _) -> Text.quote w) e.words in
      if Char.equal (peek st) '"' then (
        let from = st.i in
        let w = json_string st path ~keep:true in
        match List.assoc_opt w e.words with
        | Some v -> Some v
        | None ->
            report st ~from path P.Unknown_word (Sentence.one_of (words ()));
            None)
      else mismatch st path depth ("one of " ^ Sentence.either (words ()))
  | S.List l ->
      if Char.equal (peek st) '[' then list st path depth l
      else mismatch st path depth (Sentence.sort List)
  | S.Tuple items ->
      if Char.equal (peek st) '[' then tuple st path depth items
      else mismatch st path depth (Sentence.sort List)
  | S.Dict d ->
      if Char.equal (peek st) '{' then dict st path depth d
      else mismatch st path depth (Sentence.sort Object)
  | S.Nullable t ->
      if Char.equal (peek st) 'n' then (
        literal st path "null";
        Some None)
      else Option.map Option.some (described st path depth selves t)
  | S.Object (_, o) ->
      if Char.equal (peek st) '{' then object_ st path depth o
      else mismatch st path depth (Sentence.sort Object)
  | S.Any (_, a) -> (
      let pick =
        match peek st with
        | 'n' -> a.null
        | 't' | 'f' -> a.bool
        | '-' | '0' .. '9' -> a.number
        | '"' -> a.string
        | '[' -> a.array
        | '{' -> a.object_
        | _ -> None
      in
      match pick with
      | Some t -> described st path depth selves t
      | None -> mismatch st path depth (Sentence.either (Sentence.sorts a)))
  | S.Map (_, m) -> (
      let from = st.i in
      match m.parse with
      | None ->
          report st ~from path P.Malformed Sentence.cannot_read_here;
          skip st path depth;
          None
      | Some parse -> (
          match described st path depth selves m.inner with
          | None -> None
          | Some x -> (
              match parse x with
              | Ok y -> Some y
              | Error message ->
                  report st ~from path P.Malformed message;
                  None)))
  | S.Value -> Some (json st path depth)
  | S.Rec l ->
      if selves >= Encode.max_selves then (
        report st ~from:st.i path P.Malformed Sentence.only_itself;
        skip st path depth;
        None)
      else described st path depth (selves + 1) (Itself.force l)

and list : type a. st -> path -> int -> a S.elements -> a list option =
 fun st path depth l ->
  enter st path depth;
  let from = st.i in
  st.i <- st.i + 1;
  ws st;
  let items = ref [] and failed = ref false and n = ref 0 in
  (if Char.equal (peek st) ']' then st.i <- st.i + 1
   else
     let rec loop () =
       (match value st (P.Index !n :: path) (depth + 1) l.elt with
       | Some x -> items := x :: !items
       | None -> failed := true);
       incr n;
       ws st;
       match peek st with
       | ',' ->
           st.i <- st.i + 1;
           loop ()
       | ']' -> st.i <- st.i + 1
       | _ -> syntax st path "a ',' or a ']'"
     in
     loop ());
  let within =
    checked st ~from path () (Bounds.items ~min:l.min_items ~max:l.max_items !n)
  in
  match within with
  | Some () when not !failed -> Some (List.rev !items)
  | Some () | None -> None

(* A map's members in the document's order, each value at its member and
   each name read by the key's description, what is wrong with a name said
   at the name. A name given twice is refused, as any object's is, and so is
   one read as a key another was, which is written as one name: a kind
   reads a key in more than one spelling -- a UUID in either case. *)
and dict : type k v. st -> path -> int -> (k, v) S.dict -> (k * v) list option =
 fun st path depth d ->
  enter st path depth;
  let from = st.i in
  st.i <- st.i + 1;
  ws st;
  let items = ref [] and failed = ref false and n = ref 0 in
  (if Char.equal (peek st) '}' then st.i <- st.i + 1
   else
     (* What each key read is written as, where that may be another name
        than the one read: text is written as it is read. *)
     let spelling k =
       match d.key with
       | S.String _ -> None
       | S.Null _ | S.Bool | S.Int _ | S.Int64 _ | S.Number _ | S.Enum _
       | S.List _ | S.Tuple _ | S.Dict _ | S.Nullable _ | S.Object _ | S.Any _
       | S.Map _ | S.Value | S.Rec _ ->
           Result.to_option (Encode.run d.key k)
     in
     let repeated ~quote at =
       report st ~from:quote at P.Repeated_member Sentence.repeated_member;
       skip st at (depth + 1)
     in
     (* A map may have many thousands of names, so each is found again in a
        table rather than a tree. *)
     let names = Hashtbl.create 16 and spellings = Hashtbl.create 16 in
     let rec loop () =
       ws st;
       if not (Char.equal (peek st) '"') then syntax st path "a member's name";
       let quote = st.i in
       let name = json_string st path ~keep:true in
       ws st;
       if not (Char.equal (peek st) ':') then syntax st path "a ':'";
       st.i <- st.i + 1;
       let at = P.Member name :: path in
       (if Hashtbl.mem names name then repeated ~quote at
        else
          let k = key st ~quote (P.Name name :: path) d.key name in
          match Option.bind k spelling with
          | Some w when Hashtbl.mem spellings w -> repeated ~quote at
          | w ->
              (match (k, value st at (depth + 1) d.value) with
              | Some k, Some v -> items := (k, v) :: !items
              | _ -> failed := true);
              incr n;
              Hashtbl.replace names name ();
              Option.iter (fun w -> Hashtbl.replace spellings w ()) w);
       ws st;
       match peek st with
       | ',' ->
           st.i <- st.i + 1;
           loop ()
       | '}' -> st.i <- st.i + 1
       | _ -> syntax st path "a ',' or a '}'"
     in
     loop ());
  let within =
    checked st ~from path ()
      (Bounds.members ~min:d.min_properties ~max:d.max_properties !n)
  in
  match within with
  | Some () when not !failed -> Some (List.rev !items)
  | Some () | None -> None

(* A name, read by a description as the JSON string it was written as: text
   as it is, and anything else from the name quoted again, its problems
   joining the document's where the name is. *)
and key : type k. st -> quote:int -> path -> k S.t -> string -> k option =
 fun st ~quote at shape name ->
  match shape with
  | S.String l -> string_bounded st ~from:quote at l name
  | S.Null _ | S.Bool | S.Int _ | S.Int64 _ | S.Number _ | S.Enum _ | S.List _
  | S.Tuple _ | S.Dict _ | S.Nullable _ | S.Object _ | S.Any _ | S.Map _
  | S.Value | S.Rec _ -> (
      let quoted =
        state ~max_depth:st.max_depth ~max_problems:st.max_problems
          (Text.quote name)
      in
      (* What the quoted name has wrong is at the name, in the document. *)
      let here (p : P.t) =
        if st.placed then
          { p with place = Some { P.offset = quote; line = 0; column = 0 } }
        else { p with place = None }
      in
      let join problems =
        List.iter (fun p -> add st (here p)) (List.rev problems)
      in
      match value quoted at 0 shape with
      | v ->
          join quoted.problems;
          v
      | exception Stop p ->
          join (p :: quoted.problems);
          None
      | exception Enough ->
          join quoted.problems;
          raise Enough)

(* A tuple's items, each read by its own description at its place; a list
   of another length is a problem of the list's, said once it has ended. *)
and tuple : type a. st -> path -> int -> (a, a) S.items -> a option =
 fun st path depth items ->
  enter st path depth;
  let from = st.i in
  st.i <- st.i + 1;
  ws st;
  let setters, k = prepare_items st path depth items in
  let setters = Array.of_list setters in
  let arity = Array.length setters in
  let n = ref 0 in
  (if Char.equal (peek st) ']' then st.i <- st.i + 1
   else
     let rec loop () =
       if !n < arity then setters.(!n) ()
       else skip st (P.Index !n :: path) (depth + 1);
       incr n;
       ws st;
       match peek st with
       | ',' ->
           st.i <- st.i + 1;
           loop ()
       | ']' -> st.i <- st.i + 1
       | _ -> syntax st path "a ',' or a ']'"
     in
     loop ());
  if !n = arity then k ()
  else (
    report st ~from path
      (if !n < arity then P.Too_few else P.Too_many)
      (Sentence.exactly_items arity);
    None)

and prepare_items : type t f.
    st -> path -> int -> (t, f) S.items -> setter list * (unit -> f option) =
 fun st path depth items ->
  match items with
  | S.Items f -> ([], fun () -> Some f)
  | S.Item (prev, it) -> (
      let setters, k = prepare_items st path depth prev in
      let slot = ref Unset in
      let at = P.Index (List.length setters) :: path in
      let set () =
        slot :=
          match value st at (depth + 1) it.described with
          | Some v -> Got v
          | None -> Failed
      in
      ( setters @ [ set ],
        fun () ->
          let f = k () in
          match (f, !slot) with
          | Some f, Got v -> Some (f v)
          | Some _, (Unset | Failed) | None, _ -> None ))

(* An object's row for one reading of it. A union's members are known once
   its tag is read, so [hook] is given what decides them. *)
and start : type o f.
    st -> path -> int -> (o, f) S.fields -> hook option ref -> (o, f) row =
 fun st path depth fields hook ->
  match fields with
  | S.Build f -> Build f
  | S.Unread -> Unread
  | S.Mem (prev, mem) ->
      Mem (start st path depth prev hook, { mem; seen = false; got = Unset })
  | S.Cases (prev, cases) ->
      let slot = ref Unset in
      hook :=
        Some
          (fun ~from members -> choose st ~from path depth cases slot members);
      Cases (start st path depth prev hook, slot)

(* A member's value, read from where the text is. *)
and set st path depth = function
  | Tag _ -> ()
  | Member r -> (
      let at = P.Member r.mem.name :: path in
      match r.mem.access with
      (* The server's to give: a client sending back what it was given has
         it skipped, and it reads as its absent. *)
      | S.Read_only -> skip st at (depth + 1)
      | S.Read_write | S.Write_only ->
          r.got <-
            (match value st at (depth + 1) r.mem.shape with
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

and choose : type o c.
    st ->
    from:int ->
    path ->
    int ->
    (o, c) S.cases ->
    c slot ref ->
    (string * int) list ->
    member list * S.unknown * (int -> unit) =
 fun st ~from path depth (S.Tagged t) slot members ->
  let at = P.Member t.name :: path in
  (* A tag that cannot be written is in no document, so no case is read by
     it: the combinators refuse one where the union is built, and a union
     built directly leaves the case out, and an absent tag with it. *)
  let tag_value tag = Result.to_option (written t.shape tag) in
  let cases =
    List.filter_map
      (fun (S.Case cm as c) -> Option.map (fun v -> (v, c)) (tag_value cm.tag))
      t.cases
  in
  let tag_at = List.assoc_opt t.name members in
  let given =
    match tag_at with
    | Some quote ->
        value_after st quote;
        Some (json st at (depth + 1))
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
             object's brace where the absent one is taken. *)
          let at_value =
            match tag_at with
            | Some quote ->
                value_after st quote;
                st.i
            | None -> from
          in
          report st ~from:at_value at P.Unknown_word
            (Sentence.one_of
               (List.map (fun (tv, _) -> Value.to_string tv) cases));
          refused ()
      | Some (_, S.Case cm) -> (
          (* A case's own union is not read: an object has one union. *)
          let row = start st path depth cm.obj.fields (ref None) in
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

and object_ : type o. st -> path -> int -> o S.obj -> o option =
 fun st path depth o ->
  enter st path depth;
  match Encode.find_cases o.fields with
  | None -> uncased st path depth o
  | Some (Encode.Packed _) -> cased st path depth o

and unknown st ~from at (policy : S.unknown) =
  match policy with
  | S.Skip -> ()
  | S.Refuse -> report st ~from at P.Unknown_member Sentence.unknown_member

and uncased : type o. st -> path -> int -> o S.obj -> o option =
 fun st path depth o ->
  let from = st.i in
  st.i <- st.i + 1;
  ws st;
  let row = start st path depth o.fields (ref None) in
  let declared_members = declared row [] in
  (if Char.equal (peek st) '}' then st.i <- st.i + 1
   else
     (* Only a name the object does not describe is kept, to find it given
        twice; one it describes says so in its own [seen]. *)
     let rec loop unknowns next =
       ws st;
       if not (Char.equal (peek st) '"') then syntax st path "a member's name";
       let quote = st.i in
       let named = name_of st path declared_members ~next in
       ws st;
       if not (Char.equal (peek st) ':') then syntax st path "a ':'";
       st.i <- st.i + 1;
       let unknowns, next =
         match named with
         | Described ((Member { seen = true; _ } as m), rest) ->
             let at = P.Member (name_of_member m) :: path in
             report st ~from:quote at P.Repeated_member Sentence.repeated_member;
             skip st at (depth + 1);
             (unknowns, rest)
         | Described ((Member r as m), rest) ->
             r.seen <- true;
             set st path depth m;
             (unknowns, rest)
         | Described ((Tag _ as m), rest) ->
             set st path depth m;
             (unknowns, rest)
         | Unknown name ->
             let at = P.Member name :: path in
             if Names.mem name unknowns then (
               report st ~from:quote at P.Repeated_member
                 Sentence.repeated_member;
               skip st at (depth + 1);
               (unknowns, next))
             else (
               unknown st ~from:quote at o.unknown;
               skip st at (depth + 1);
               (Names.add name unknowns, next))
       in
       ws st;
       match peek st with
       | ',' ->
           st.i <- st.i + 1;
           loop unknowns next
       | '}' -> st.i <- st.i + 1
       | _ -> syntax st path "a ',' or a '}'"
     in
     loop Names.empty declared_members);
  finish st path ~from row

(* A member's name, at its quote, matched against the members an object
   describes where it stands in the text: a name with no escape is never
   copied unless it is one the object does not describe. *)
and name_of st path members ~next =
  let start = st.i + 1 in
  match plain_name st.s start st.len with
  | Some stop -> (
      st.i <- stop + 1;
      let len = stop - start in
      (* A document most often gives the members in the order they are
         declared, so the one after the last found is tried first. *)
      let found =
        match next with
        | m :: _ when named_so m st.s ~start ~len -> next
        | _ -> described_by st.s ~start ~len members
      in
      match found with
      | m :: rest -> Described (m, rest)
      | [] -> Unknown (String.sub st.s start len))
  | None ->
      (* Escapes or text past ASCII: read as any string is, checked. *)
      let name = json_string st path ~keep:true in
      let rec find = function
        | [] -> Unknown name
        | m :: rest ->
            if String.equal (name_of_member m) name then Described (m, rest)
            else find rest
      in
      find members

and cased : type o. st -> path -> int -> o S.obj -> o option =
 fun st path depth o ->
  let from = st.i in
  st.i <- st.i + 1;
  ws st;
  let members =
    if Char.equal (peek st) '}' then (
      st.i <- st.i + 1;
      [])
    else
      let rec loop names acc =
        ws st;
        if not (Char.equal (peek st) '"') then syntax st path "a member's name";
        let quote = st.i in
        let name = json_string st path ~keep:true in
        let at = P.Member name :: path in
        ws st;
        if not (Char.equal (peek st) ':') then syntax st path "a ':'";
        st.i <- st.i + 1;
        ws st;
        (* What skipping finds inside a member is said once: by its reading
           when the object or its case describes it, and here when neither
           does. *)
        let before = st.problems in
        st.problems <- [];
        (match skip ~remember:true st at (depth + 1) with
        | () -> ()
        | exception Enough ->
            st.problems <- st.problems @ before;
            raise Enough);
        let inside = st.problems in
        st.problems <- before;
        st.listed <- st.listed - List.length inside;
        let names, acc =
          if Names.mem name names then (
            report st ~from:quote at P.Repeated_member Sentence.repeated_member;
            List.iter (add st) (List.rev inside);
            (names, acc))
          else (Names.add name names, (name, quote, inside) :: acc)
        in
        ws st;
        match peek st with
        | ',' ->
            st.i <- st.i + 1;
            loop names acc
        | '}' ->
            st.i <- st.i + 1;
            List.rev acc
        | _ -> syntax st path "a ',' or a '}'"
      in
      loop Names.empty []
  in
  let stop = st.i in
  let hook = ref None in
  let row = start st path depth o.fields hook in
  let own, case_unknown, fill =
    match !hook with
    | Some h ->
        h ~from (List.map (fun (name, quote, _) -> (name, quote)) members)
    | None -> ([], S.Skip, fun _from -> ())
  in
  let declared_members = declared row own in
  (* A member neither describes is refused where either refuses one. *)
  let policy =
    match (o.unknown, case_unknown) with
    | S.Skip, S.Skip -> S.Skip
    | S.Refuse, _ | _, S.Refuse -> S.Refuse
  in
  List.iter
    (fun (name, quote, inside) ->
      match
        List.find_opt
          (fun m -> String.equal (name_of_member m) name)
          declared_members
      with
      | Some m ->
          value_after st quote;
          set st path depth m
      | None ->
          unknown st ~from:quote (P.Member name :: path) policy;
          List.iter (add st) (List.rev inside))
    members;
  fill from;
  st.i <- stop;
  finish st path ~from row

let read ?(line = 1) st shape =
  let from = st.i in
  let read () =
    let v = value st [] 0 shape in
    ws st;
    if not (at_end st) then syntax st [] st.ends;
    v
  in
  let located = function
    | Ok v -> Ok v
    | Error problems -> Error (Place.locate_from st.s ~from ~line problems)
  in
  located
  @@
  match read () with
  | exception Stop p -> Error [ p ]
  | exception Enough ->
      let message = Sentence.too_many_problems ~max_problems:st.max_problems in
      Error
        (List.rev
           ({ P.at = []; place = None; code = P.Too_many_problems; message }
           :: st.problems))
  | v -> (
      match (v, st.problems) with
      | Some v, [] -> Ok v
      | None, [] ->
          Error
            [
              {
                P.at = [];
                place = None;
                code = P.Malformed;
                message = Sentence.could_not_read;
              };
            ]
      | _, problems -> Error (List.rev problems))

let run ?max_depth ?max_problems ?(placed = true) shape s =
  read { (state ?max_depth ?max_problems s) with placed } shape

(* JSON Lines (jsonlines.org): a value a line, each line read alone, so one
   torn line hides no other. A line holding nothing but spaces is no value,
   and is skipped, as ndjson allows. Each line is read where it is in the
   text, so a problem's offset, and the byte its sentence names, are the
   text's, and its line is counted as Place counts one -- a CR alone ends
   one too. *)
let lines ?max_depth ?max_problems shape text =
  let len = String.length text in
  let rec blank i stop =
    i >= stop
    ||
    match text.[i] with
    | ' ' | '\t' | '\r' -> blank (i + 1) stop
    | _ -> false
  in
  (* The lines a CR alone ends before [stop]: a CR just before it is its CR
     LF's. *)
  let rec breaks i stop n =
    if i >= stop - 1 then n
    else breaks (i + 1) stop (if Char.equal text.[i] '\r' then n + 1 else n)
  in
  let rec go start line acc =
    if start >= len then List.rev acc
    else
      let stop =
        match String.index_from_opt text start '\n' with
        | Some i -> i
        | None -> len
      in
      let acc =
        if blank start stop then acc
        else
          read ~line
            {
              (state ?max_depth ?max_problems text) with
              i = start;
              len = stop;
              ends = "the end of the line";
            }
            shape
          :: acc
      in
      go (stop + 1) (breaks start stop line + 1) acc
  in
  go 0 1 []

(* One JSON number, as RFC 8259 §6 writes one: what a printed client writes
   a number as, so [007], [+3] and [.5] are none. *)
let json_number s =
  let n = String.length s in
  let digit i = i < n && s.[i] >= '0' && s.[i] <= '9' in
  let rec digits i = if digit i then digits (i + 1) else i in
  let start = if n > 0 && Char.equal s.[0] '-' then 1 else 0 in
  let integer =
    if start < n && Char.equal s.[start] '0' then Some (start + 1)
    else if digit start then Some (digits start)
    else None
  in
  let fraction i =
    if i < n && Char.equal s.[i] '.' then
      if digit (i + 1) then Some (digits (i + 1)) else None
    else Some i
  in
  let exponent i =
    if i < n && (Char.equal s.[i] 'e' || Char.equal s.[i] 'E') then
      let i =
        if i + 1 < n && (Char.equal s.[i + 1] '+' || Char.equal s.[i + 1] '-')
        then i + 2
        else i + 1
      in
      if digit i then Some (digits i) else None
    else Some i
  in
  match Option.bind (Option.bind integer fraction) exponent with
  | Some i -> i = n
  | None -> false

let wrong_sort (p : P.t) =
  match p.code with
  | P.Unexpected_type -> true
  | P.Syntax | P.Too_deep | P.Required | P.Too_small | P.Too_large
  | P.Not_a_multiple | P.Too_short | P.Too_long | P.Too_few | P.Too_many
  | P.Unknown_word | P.Unknown_member | P.Repeated_member | P.Malformed
  | P.Too_many_problems ->
      false

(* A scalar's text is the JSON it is written as, and a string's is itself:
   text that reads as a number or a boolean is tried as one first, and
   read as a string where the description is of another sort -- [20] for a
   name -- as is any other text. *)
let text shape s =
  let as_written s =
    read { (state s) with text = true; placed = false } shape
  in
  let as_string () = as_written (Text.quote s) in
  (* Quoted, text that is not UTF-8 is a document that is not JSON, which
     says nothing of a text that never was. *)
  if not (String.is_valid_utf_8 s) then
    Error
      [
        {
          P.at = [];
          place = None;
          code = P.Malformed;
          message = Sentence.not_utf8;
        };
      ]
  else if String.equal s "true" || String.equal s "false" || json_number s then
    match as_written s with
    | Error problems when List.for_all wrong_sort problems -> as_string ()
    | read -> read
  else as_string ()
