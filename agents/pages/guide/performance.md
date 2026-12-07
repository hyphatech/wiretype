# Performance

How fast wiretype reads and writes JSON and TOML, and what it allocates, beside yojson, jsont and toml doing the same work.

Measured on 2026-12-07, on an Apple M4 Pro on mains power, with OCaml 5.5.2
without flambda, in the release profile: wiretype 0.8.0, yojson 3.0.0 with
ppx_yojson_conv v0.17.1, jsont 0.4.0 and toml 7.1.0. Each figure is the
median of 10 processes, each fitting a line through 500 ms of calls by
bechamel; in brackets, its 95% interval. Before a row is measured, each
library is checked to read back what each writes as the same value, so
every row is the same work.

Speed is in MB of the document read, or written, a second; allocation in
words of memory a byte, the minor and the major heap together.

## The documents

- **An answer**: a list of records of nine members, as an API returns it.
- **A timeline of posts**: text in many scripts with escapes, a nested
  author and members left out, as twitter.json is.
- **A map of polygons**: mostly numbers of seventeen digits, as
  canada.json is.
- **A catalogue of events**: maps of ids to names and records of short
  members, as citm_catalog.json is, read as a tree alone.
- **A manifest**: a package's TOML, with tables, maps of tables and an
  array of tables.

Each is made from a fixed seed, so every run reads and writes the same
bytes.

## The figures

### JSON read by a description

| MB/s | wiretype | yojson | jsont |
|---|--:|--:|--:|
| an answer of 5 records | 277 (258–282) | 119 (116–121) | 89.4 (87.7–90.8) |
| an answer of 50 records | 291 (272–293) | 122 (120–123) | 93.8 (93.2–94.6) |
| a timeline of 300 posts | 264 (249–268) | 136 (134–138) | 124 (120–126) |
| a map of 20 polygons | 150 (148–151) | 83.2 (79.5–84.0) | 128 (119–130) |

| words a byte | wiretype | yojson | jsont |
|---|--:|--:|--:|
| an answer of 5 records | 3.02 | 2.06 | 6.38 |
| an answer of 50 records | 2.88 | 1.95 | 6.12 |
| a timeline of 300 posts | 2.56 | 1.10 | 3.25 |
| a map of 20 polygons | 1.93 | 1.70 | 1.63 |

### JSON written by a description

| MB/s | wiretype | yojson | jsont |
|---|--:|--:|--:|
| an answer of 5 records | 427 (417–438) | 414 (390–424) | 50.1 (48.4–51.7) |
| an answer of 50 records | 445 (432–450) | 322 (318–327) | 125 (124–127) |
| a timeline of 300 posts | 369 (364–372) | 305 (301–311) | 225 (210–227) |
| a map of 20 polygons | 122 (120–123) | 34.5 (34.0–34.8) | 72.8 (71.0–74.3) |

| words a byte | wiretype | yojson | jsont |
|---|--:|--:|--:|
| an answer of 5 records | 0.65 | 1.48 | 11.0 |
| an answer of 50 records | 0.61 | 1.64 | 2.75 |
| a timeline of 300 posts | 0.77 | 1.05 | 1.23 |
| a map of 20 polygons | 4.54 | 5.09 | 0.75 |

### JSON read as a tree

| MB/s | wiretype | yojson | jsont |
|---|--:|--:|--:|
| an answer of 50 records | 184 (169–187) | 129 (126–130) | 125 (123–126) |
| a timeline of 300 posts | 188 (184–189) | 150 (142–154) | 124 (123–126) |
| a map of 20 polygons | 150 (146–151) | 98.0 (94.9–99.6) | 96.9 (91.3–98.4) |
| a catalogue of 300 events | 154 (141–155) | 141 (132–144) | 95.3 (92.7–96.2) |

| words a byte | wiretype | yojson | jsont |
|---|--:|--:|--:|
| an answer of 50 records | 2.97 | 1.29 | 4.69 |
| a timeline of 300 posts | 2.43 | 0.76 | 2.43 |
| a map of 20 polygons | 1.65 | 1.09 | 2.01 |
| a catalogue of 300 events | 2.33 | 0.91 | 3.26 |

### JSON read with every problem found

| MB/s | wiretype |
|---|--:|
| a timeline of 300 posts, 50 problems | 198 (194–201) |

| words a byte | wiretype |
|---|--:|
| a timeline of 300 posts, 50 problems | 2.58 |

### TOML parsed, kept to the byte

| MB/s | wiretype | toml |
|---|--:|--:|
| a manifest of 40 dependencies | 90.1 (86.2–91.4) | 56.0 (54.3–57.3) |
| an answer of 50 records | 62.1 (59.3–62.8) | 47.6 (45.0–47.9) |
| an answer of 2000 records | 42.9 (42.7–43.2) | 23.3 (22.8–23.5) |

| words a byte | wiretype | toml |
|---|--:|--:|
| a manifest of 40 dependencies | 6.33 | 10.3 |
| an answer of 50 records | 7.34 | 13.3 |
| an answer of 2000 records | 7.34 | 43.0 |

### TOML read by a description

| MB/s | wiretype |
|---|--:|
| a manifest of 40 dependencies | 76.2 (69.7–77.4) |
| an answer of 50 records | 52.8 (50.1–53.5) |
| an answer of 2000 records | 35.6 (35.0–36.1) |

| words a byte | wiretype |
|---|--:|
| a manifest of 40 dependencies | 8.75 |
| an answer of 50 records | 9.83 |
| an answer of 2000 records | 9.74 |

### TOML written

| MB/s | wiretype | toml |
|---|--:|--:|
| a manifest of 40 dependencies | 203 (191–207) | 65.5 (63.7–66.9) |
| an answer of 50 records | 220 (215–223) | 55.5 (54.2–55.9) |
| an answer of 2000 records | 97.1 (94.7–98.0) | 52.3 (51.0–52.6) |

| words a byte | wiretype | toml |
|---|--:|--:|
| a manifest of 40 dependencies | 2.70 | 9.27 |
| an answer of 50 records | 2.66 | 10.6 |
| an answer of 2000 records | 2.96 | 10.4 |

### TOML edited: one member changed

| MB/s | wiretype |
|---|--:|
| a manifest of 40 dependencies | 55.8 (52.9–56.8) |
| an answer of 50 records | 44.5 (44.1–45.3) |
| an answer of 2000 records | 24.2 (23.8–24.7) |

| words a byte | wiretype |
|---|--:|
| a manifest of 40 dependencies | 10.7 |
| an answer of 50 records | 11.5 |
| an answer of 2000 records | 11.4 |

## Running it again

```sh
make bench
make bench ARGS='--only toml --processes 3'
```

Each run is kept under `_build/bench/` by its time, with its profiles;
`bench table DIR` draws its tables again. Where samply is installed, each
of wiretype's rows is profiled too, and the run says where its time and
its words go.
