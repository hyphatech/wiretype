# TOML

Read and write TOML by the same description as JSON, and edit a TOML file keeping its comments and layout.

`Wiretype.Toml.decode` reads a TOML 1.1 document by a description: the same
description that reads JSON, with the same problems in the same words, each
at its line and column. `Wiretype.Toml.encode` writes a value by it as a TOML
1.0 document, which every TOML reader reads.

```ocaml
val decode :
  ?max_depth:int -> ?max_problems:int -> 'a t -> string -> ('a, Problem.t list) result
val encode : 'a t -> 'a -> (string, Unwritable.t) result
```

```ocaml title="toml_config.ml"
(* A file a person keeps by hand, read by the description its type derives:
   the same description that reads JSON, with every problem at its line; and
   written by it, as a file a person reads. *)

module J = Wiretype

type preset = {
  model : string;
  stages : int; [@min 1] [@max 8]
  budget : float option;
}
[@@deriving wiretype]

let read text =
  match J.Toml.decode preset_shape text with
  | Ok p ->
      Printf.printf "%s, %d stages, %s\n" p.model p.stages
        (match p.budget with
        | Some b -> Printf.sprintf "%g to spend" b
        | None -> "no budget")
  | Error problems -> print_endline (J.Problem.list_to_string problems)

let () =
  read
    {|model = "sonnet"
stages = 3
budget = 20  # a whole number reads as a float
|};
  read {|model = "sonnet"
stages = 12
|};
  match
    J.Toml.encode preset_shape { model = "opus"; stages = 2; budget = None }
  with
  | Ok text -> print_string text
  | Error u -> print_endline (J.Unwritable.to_string u)
```

```text
sonnet, 3 stages, 20 to spend
2:10: stages: This must be at most 8. (too_large)
model = "opus"
stages = 2
```

## TOML onto a description

A document is a table, so it is read by a description of an object, a map
or any value. Any other is refused at the start of the document. A table is
an object or a map, and an array, an array of tables among them, a list or
a tuple. What TOML says beside JSON is read as TOML means it:

- **An integer is typed.** TOML writes one in 64 bits. `int` refuses one
  past OCaml's 63 as too large, or too small. A float reads as a whole
  number where JSON's reader would read its digits as one: `80.0` does,
  `80.5` does not.
- **A float takes a whole number**, since a person writes `budget = 20`,
  where a double is it exactly, as JSON's reader reads digits: one past 2^53
  that a double would round, `9007199254740993`, is refused in both formats
  alike, and an `int64` holds it.
  `inf`, `-inf` and `nan`, which TOML writes, read as they are.
- **A date is a value of its own.** `instant` reads an offset date-time and
  `date` a local date, never text, and `string` never a date. Any value
  keeps each as it is, a `Date_time`, a `Date` or a `Time`.
- **Nothing is null.** A member that may be `None` is one left out, and a
  `nullable` value that is there is that value.
- **A map's name is text**, as a key always is: a map keyed by dates reads
  `2026-12-04 = 1` as JSON reads `{"2026-12-04": 1}`.

Every other rule is JSON's: what is required, what a member left out reads
as, what an object does with a member it does not describe, how a union
finds its case by its tag wherever the tag is, and every bound. The two
formats are held to one verdict by rows of descriptions, each with a
document in each format that must be read alike.

## Its problems

Each problem is at its place: a value's at the value, a member's name at
its key, and what an object or a list says of itself -- a member missing,
a count past its bound -- where the table is first given, its header's name
or its brace, or the array's bracket. The document's own is at its start.

```text
2:10: stages: This must be at most 8. (too_large)
1:2: server.host: This is required. (required)
```

| Code | What is wrong |
|---|---|
| `syntax` | not TOML, or not UTF-8: reported alone |
| `too_deep` | nested past the limit: reported alone |
| `repeated_member` | a key or a table given twice, a value made a table, an inline table or an array written whole added to |
| `too_large`, `too_small` | an integer past 64 bits, which TOML says is an error, or a float past a double |

and every code a description's own problems have, as for JSON. A key given
twice is at that key, and a table given twice at its name in the header.
Every such problem is listed, with the rest of the document read.
`max_depth` is how deep the document may nest, counted as JSON's reader
counts it: the document's own table is one level, as JSON's top object is,
and each table and array inside it one more, whether a header, a dotted key
or brackets make it, so a limit of 0 reads no document. It is 512 unless
given and never more than 10,000. `max_problems` is JSON's too.

## Writing

`encode` writes a table's own members first, a line each, then each table
inside it under its header, whatever order its members were declared in. A
table that holds only tables is left to their headers. A list of objects is
an array of tables, and any other list an array on one line, an object
inside it an inline table. A float is written as one, `1.0` and never `1`,
`inf` and `nan` among them. An instant is an offset date-time and a date a
local date, never text. A key is bare where TOML allows one.

```text
host = "a"
port = 80
tags = ["p", "q"]
ratio = 0.5
started = 2026-12-04T08:30:00.5Z
day = 2026-12-04

[owner]
name = "b"
```

What every value written reads back as is checked on every test run, for
any value and for a description, and what JSON's writer refuses TOML's
refuses at the same place in the same words. TOML has no null, so what it
cannot write is refused too, as `unspellable`:

| What | Why |
|---|---|
| `None` in a list, a map or any value | nothing stands in its place |
| a member that writes `null`, left out where its absent is not `null` | it would read back as its absent |
| a document that is not a table | a description of an object or a map is one |

## The document

`Wiretype.Toml.Document` reads a document whole and keeps its text, so it
prints back byte for byte: every comment, every space, every spelling.

```ocaml
val parse : ?max_depth:int -> string -> (t, Problem.t list) result
val to_string : t -> string
val write : 'a t -> t -> 'a -> (t, Unwritable.t) result
```

`write` puts a value into the document as a person would edit the file:
the value is compared with what the document holds, and only what reads
differently is changed, so every comment, space and spelling elsewhere
stays.

```ocaml title="toml_document.ml"
(* A file a person keeps, read whole and printed back to the byte, then a
   value written into it: only the member that changed is changed. *)

module J = Wiretype

type server = { host : string; port : int; [@default 80] workers : int option }
[@@deriving wiretype]

type settings = { server : server } [@@deriving wiretype]

let text =
  {|# Where the server listens.
[server]
host = "0.0.0.0"  # every interface
port = 8080       # behind the proxy
|}

let () =
  match J.Toml.Document.parse text with
  | Error problems -> print_endline (J.Problem.list_to_string problems)
  | Ok doc -> (
      Printf.printf "kept to the byte: %b\n"
        (String.equal (J.Toml.Document.to_string doc) text);
      let changed =
        { server = { host = "127.0.0.1"; port = 80; workers = Some 4 } }
      in
      match J.Toml.Document.write settings_shape doc changed with
      | Ok doc -> print_string (J.Toml.Document.to_string doc)
      | Error u -> print_endline (J.Unwritable.to_string u))
```

```text
kept to the byte: true
# Where the server listens.
[server]
host = "127.0.0.1"  # every interface
workers = 4
```

- **A member whose value is unchanged keeps its bytes**, however it is
  spelt: `port = 0x50` stays while the port is 80, and `budget = 20` while
  the budget is 20.0.
- **A changed value is replaced in place**: its key, the spaces around `=`
  and a comment after it stay, under a dotted key too. An inline table or an
  array is replaced whole.
- **A member the value no longer has is removed with its lines**, and with
  the comment lines right above it with no blank line between, which said
  what it was. A table goes with its header, its lines and every table
  inside it. The comment above the next header stays.
- **A member set back to its default leaves the file**, as `port` does
  above, and a new one at its default is not added.
- **A new member goes after its table's last**, indented and spaced as that
  one is, as `workers` does above. Under a table of dotted keys it is a
  dotted key too. A new table goes after its table's last, under its own
  header -- under a table of dotted keys, as an inline table on a dotted
  line -- and the document's own lines before its first header.
- **An array of tables is matched element by element**: an element added
  goes after the last, one removed is removed whole.
- **A member the description does not declare stays**, since the file is
  the person's. In a map or any value, every member is the value's, and
  another case's member is its union's.

A line added ends as the document's lines do, CR LF too. What the value
cannot be written as is refused as `encode` refuses it, and the document is
left as it was.

## What it reads

All of TOML 1.1: the 1.1 files of toml-test, TOML's own conformance suite,
run whole on every test run. Every valid file is read, by a description of
any value, to the value the suite gives for it, and printed back to its
bytes, and every invalid file is refused.

A table is an `Object`, its members in the order the text first gives them,
and an array of tables an `Array`. An integer is an `Int`, exact to 64
bits, in any base it is written in. A float is a `Number`, `inf` and `nan`
among them. A date or a time is a `Date_time`, a `Date` or a `Time`, as
written: a time without its seconds has them at 0, and a fraction past the
nanosecond is dropped, not rounded, as TOML asks. A newline in a multi-line
string is read as LF, CR LF too, so a document reads alike whatever ends its
lines.
