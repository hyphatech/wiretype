# wiretype

[![ci](https://img.shields.io/github/actions/workflow/status/hyphatech/wiretype/ci.yml?branch=main&label=ci)](https://github.com/hyphatech/wiretype/actions/workflows/ci.yml)
[![release](https://img.shields.io/github/v/release/hyphatech/wiretype?label=release)](https://github.com/hyphatech/wiretype/releases)
[![license](https://img.shields.io/github/license/hyphatech/wiretype)](LICENSE)
![OCaml 5.5+](https://img.shields.io/badge/OCaml-5.5%2B-EC6813?logo=ocaml&logoColor=white)
[![Hypha Stack](https://img.shields.io/badge/Hypha-Stack-d4a820?labelColor=15120e)](https://hyphatech.io/stack/)

Data contracts for modern OCaml.

Strict, light and derived from your types. Built for JSON Schema, Zod and Melange.

**Documentation**: [hyphatech.github.io/wiretype](https://hyphatech.github.io/wiretype/)

## Features

- **Derived from your types**: your records, variants and recursive types are the contract, their bounds and docs included.
- **Every problem at once**: invalid input is refused with every mistake, each at its path and its line with a code a client can act on.
- **TOML too**: the description that reads JSON reads the TOML 1.1 file a person keeps by hand, with the same verdict in the same words.
- **JSON Schema, Zod and Melange**: one walk prints all three, and the Zod and the Melange module are held to the server's verdict on every test run, so a form finds what is wrong before it sends.

## Performance

In MB per second, higher is faster, measured with `make bench` on an Apple M4
Pro. [Performance](https://hyphatech.github.io/wiretype/guide/performance/)
has every figure, with memory use.

Reading JSON into a type:

| Document | wiretype | yojson | jsont |
|---|--:|--:|--:|
| API answer, 50 records | 291 | 122 | 94 |
| Timeline, 300 posts | 264 | 136 | 124 |
| Map, 20 polygons | 150 | 83 | 128 |

Writing JSON from a type:

| Document | wiretype | yojson | jsont |
|---|--:|--:|--:|
| API answer, 50 records | 445 | 322 | 125 |
| Timeline, 300 posts | 369 | 305 | 225 |
| Map, 20 polygons | 122 | 35 | 73 |

Parsing TOML:

| Document | wiretype | toml |
|---|--:|--:|
| Manifest, 40 dependencies | 90 | 56 |
| API answer, 2000 records | 43 | 23 |

Writing TOML:

| Document | wiretype | toml |
|---|--:|--:|
| Manifest, 40 dependencies | 203 | 66 |
| API answer, 2000 records | 97 | 52 |

## Install

```sh
opam repo add open-opam https://github.com/open-opam/opam-repository.git
opam install wiretype ppx_wiretype
```

Add to your `dune`:

```lisp
(libraries wiretype)
(preprocess (pps ppx_wiretype))
```

## Example

```ocaml
type line = {
  sku : string;
  quantity : int; [@min 1] [@max 99]  (** how many *)
  note : string option; [@max_length 200]
}
[@@deriving wiretype]
(** A line of an order. *)
```

Reading a document that gets two members wrong:

```ocaml
Wiretype.Json.decode line_shape {|{"sku": "A1", "quantity": 120, "note": 7}|}
```

is `Error` with both problems, each printed by `Problem.to_string` as its
line and column, its path, a sentence and its code:

```text
1:27: quantity: This must be at most 99. (too_large)
1:40: note: This must be text, not a number. (unexpected_type)
```

The [quick start](https://hyphatech.github.io/wiretype/quick-start/) runs it,
and prints the same description as JSON Schema and Zod.

## With an agent

Every package of wiretype installs its documentation for an agent with it,
at `$(opam var <package>:doc)`: `llms.txt`, and every page in Markdown. An
agent reads it when your project's `AGENTS.md` tells it to:

```md
Before working with wiretype, read `llms.txt` in `$(opam var <package>:doc)`,
for any wiretype package the project installs, then the pages it lists for the
parts you need, and use those parts rather than writing your own.
```

## Contributing

See [AGENTS.md](AGENTS.md).

## Licence

MIT, copyright Hypha Technologies Ltd. See [LICENSE](LICENSE).
