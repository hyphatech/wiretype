# Melange

Print a walk's components as a Melange module that reads and writes in the browser as the server does.

`Schema.Melange.components` prints the components of a walk as one OCaml
module for a browser, over Melange's `Js.Json`, `Js.Date` and `Js.Dict`
alone. It has a type per component and the functions that read and write
it, each listing every problem at its place with the server's codes and
sentences, so a form finds what is wrong before it sends. The module needs
no library, and a native user of wiretype installs nothing new.

## Printing

```ocaml title="melange.ml"
module J = Wiretype

type line = {
  sku : string;
  quantity : int; [@min 1] [@max 99]  (** how many *)
  note : string option; [@max_length 200]
}
[@@deriving wiretype]
(** A line of an order. *)

let () =
  let ctx = J.Schema.create () in
  ignore (J.Schema.walk ctx Encode ~at:"line" line_shape : J.Schema.t);
  match J.Schema.errors ctx with
  | e :: _ ->
      prerr_endline (J.Schema.error_to_string e);
      exit 1
  | [] ->
      print_string
        (J.Schema.Melange.components
           ~header:"Written by examples/melange.ml; run it again to rewrite."
           (J.Schema.components ctx))
```

`~header` is the module's first comment: what wrote it, and how to write it
again. The module it prints holds, for the line:

```ocaml
type line = { sku : string; quantity : int; note : string option; }

val decode_line : string -> (line, Problem.t list) result
val line_of_json : Js.Json.t -> (line, Problem.t list) result
val encode_line : line -> (string, Problem.t list) result
val line_to_json : line -> (Js.Json.t, Problem.t list) result
```

Save it beside your Melange code, as a module of its own, and call
`decode_line` on what a form holds.

## What the module holds

It opens with a `Problem` -- `{ at; code; message }`, `at` the path
`Problem.path` prints, `code` the server's codes and `message` its
sentences -- and the kinds' types: `Instant.t` over a `Js.Date.t`,
`Duration.t` over milliseconds, `Uuid.t` over the lower-case text.

Then each component given, named flat by `Melange.name`: for `OrderLine`
the type `order_line`, `decode_order_line` from text and
`order_line_of_json` from a `Js.Json.t`, `encode_order_line` to text and
`order_line_to_json`. Each lists every problem, reading and writing alike,
since the browser's writer is where a form finds what is wrong before it
sends.

## What each schema becomes

| Schema | OCaml |
|---|---|
| any JSON | `Js.Json.t` |
| null | `unit` |
| a number | `float` |
| an integer | `int` where both its bounds lie within 32 bits, which Melange's `int` holds; otherwise a whole `float`, refused past 2^53 as `z.int()` refuses it |
| a string | `string`, its length counted in code points |
| an enum | a variant, a constructor per word |
| a list | an `array` |
| a tuple | a tuple |
| a map | an array of pairs, in the document's order |
| an object | a record; one with no kind is named by its place, `order_line_note`, and one with no members is `unit` |
| a member that may be left out | an `option`; absent and `null` are both `None` where it is nullable too |
| a value of several sorts | a variant by sort: `Boolean of _`, `Number of _`, `String of _`, `Array of _`, `Object of _` |
| a union by tag | a variant, a constructor per case with the case's members as an inline record |
| an instant, a duration, a UUID | the module's own abstract types |

A name is made as OCaml wants one: a field in lower case with each run of
other characters as `_`, a quote kept only after its first character, a
keyword given `_` after it, and a name with no letter or digit `empty`; a
constructor
with its first letter raised, `W` before a digit; a twin gets `_2`. A
word may be `None`, `Some`, `Ok` or `Error`: the module declares the
stdlib's again after its types, so `None` there is the option's and a
word's own is reached through its type, `(None : phase)`. A member's `~field` names its record's field instead -- `kind` for a member
`"type"`, not `type_` -- and the deriver gives it wherever a field is
renamed. A schema that is no object or enum is an alias of what it prints
as.

## Where the browser differs

The browser differs from the server in these places, by design, each where
JavaScript decides it:

- a whole number past 2^53, which a double holds only as its neighbour, is
  refused by an integer, where the server reads it;
- a whole number written as digits no double is exactly is read by a number
  as the double nearest it, since `JSON.parse` has rounded it, where the
  server refuses it; and one the browser would write so is refused;
- a member given twice is read as the last of them, as `JSON.parse` reads
  it, where the server refuses it;
- a URI is held to the browser's `URL`, not to the server's grammar;
- text that is not JSON is a `syntax` problem at the document, where the
  server names the member it was reading;
- a map's names that are array indices, `"1"`, are written first, as a
  JavaScript object orders them;
- a union's tag that its description leaves out on writing is written;
- `-0` is written `0`, and a number of 17 to 21 digits before its point in
  full, where the server writes it with an exponent: each reads as the
  same number;
- the problems are listed in the order the module reads an object's
  members, its description's, not the document's, so past a place nested
  too deep, where both stop, each lists what it reached.

Everywhere else, the module reads and writes as the server does: one file
of rows is read through `Json.decode` and through the printed module on
every test run, and held to the same problems, each row of a difference
saying the browser's own.
