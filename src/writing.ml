let digit b d = Buffer.add_char b (Char.chr (Char.code '0' + d))

(* The digits of [-m]: counted from the negative side, where [min_int] has a
   value of its own. *)
let rec negated b m =
  if m > -10 then digit b (-m)
  else (
    negated b (m / 10);
    digit b (-(m mod 10)))

let int b n =
  if n < 0 then (
    Buffer.add_char b '-';
    negated b n)
  else negated b (-n)

(* Every digit but the last of a 64-bit integer is one of OCaml's 63. *)
let int64 b n =
  let rest = Int64.div n 10L and last = Int64.to_int (Int64.rem n 10L) in
  if Int64.equal rest 0L then (
    if last < 0 then Buffer.add_char b '-';
    digit b (Int.abs last))
  else (
    int b (Int64.to_int rest);
    digit b (Int.abs last))

(* What each byte is to the writer, read once a byte: written as it is,
   escaped, or the start of a character past ASCII. *)
let plain = '\000'
let escaped = '\001'

let classes =
  String.init 256 (fun i ->
      match Char.chr i with
      | '"' | '\\' | '\x00' .. '\x1F' | '\x7F' -> escaped
      | '\x80' .. '\xFF' -> '\002'
      | _ -> plain)

let class_of c = String.unsafe_get classes (Char.code c)

let escape b c =
  match c with
  | '"' -> Buffer.add_string b {|\"|}
  | '\\' -> Buffer.add_string b {|\\|}
  | '\n' -> Buffer.add_string b {|\n|}
  | '\r' -> Buffer.add_string b {|\r|}
  | '\t' -> Buffer.add_string b {|\t|}
  | c ->
      Buffer.add_string b "\\u00";
      Buffer.add_char b "0123456789ABCDEF".[Char.code c lsr 4];
      Buffer.add_char b "0123456789ABCDEF".[Char.code c land 15]

(* The text between escapes is written a run at a time, since most strings
   have none. Where it is [check]ed, a byte past ASCII starts a character
   that is decoded and stepped over whole, and the first that is not UTF-8
   ends the writing. A function of its own, not a closure, as it runs for
   every string a document has. *)
let rec run b s ~check from i =
  if i = String.length s then (
    Buffer.add_substring b s from (i - from);
    true)
  else
    let c = String.unsafe_get s i in
    let k = class_of c in
    if Char.equal k plain then run b s ~check from (i + 1)
    else if Char.equal k escaped then (
      Buffer.add_substring b s from (i - from);
      escape b c;
      run b s ~check (i + 1) (i + 1))
    else if not check then run b s ~check from (i + 1)
    else
      let d = String.get_utf_8_uchar s i in
      Uchar.utf_decode_is_valid d
      && run b s ~check from (i + Uchar.utf_decode_length d)

let string b s =
  Buffer.add_char b '"';
  ignore (run b s ~check:false 0 0 : bool);
  Buffer.add_char b '"'

let utf_8 b s =
  Buffer.add_char b '"';
  run b s ~check:true 0 0
  &&
  (Buffer.add_char b '"';
   true)
