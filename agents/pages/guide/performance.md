# Performance

How fast wiretype reads and writes JSON and TOML, and how much memory it uses, beside yojson, jsont and toml.

Each table compares wiretype with the libraries that do the same job: yojson,
with ppx_yojson_conv, and jsont for JSON, and toml for TOML. Before anything is
measured, every library is checked to produce the same value from the same
document, so each row compares the same work.

- **Speed** is megabytes of document read or written per second. Higher is
  faster.
- **Memory** is words allocated per byte of document. Lower is better.
- Each figure is the median of 10 runs. The range in brackets is its 95%
  confidence interval.

The figures were measured on an Apple M4 Pro. They differ from one machine to
another, and `make bench` measures them again on yours.

## The documents

- **API answer**: a list of records of nine fields, as an API returns it.
- **Timeline**: posts with text in many scripts and escapes, a nested author
  and fields left out, shaped like twitter.json.
- **Map**: polygons, mostly numbers of seventeen digits, shaped like
  canada.json.
- **Catalogue**: maps of ids to names and records of short fields, shaped like
  citm_catalog.json.
- **Manifest**: a package's TOML file, with tables, maps of tables and an
  array of tables.

Each is generated from a fixed seed, so every run measures the same bytes.

## Reading JSON into a type

Speed, in MB per second. Higher is faster.

| Document | wiretype | yojson | jsont |
|---|--:|--:|--:|
| API answer, 5 records | 277 (258–282) | 119 (116–121) | 89.4 (87.7–90.8) |
| API answer, 50 records | 291 (272–293) | 122 (120–123) | 93.8 (93.2–94.6) |
| Timeline, 300 posts | 264 (249–268) | 136 (134–138) | 124 (120–126) |
| Map, 20 polygons | 150 (148–151) | 83.2 (79.5–84.0) | 128 (119–130) |

Memory, in words allocated per byte. Lower is better.

| Document | wiretype | yojson | jsont |
|---|--:|--:|--:|
| API answer, 5 records | 3.02 | 2.06 | 6.38 |
| API answer, 50 records | 2.88 | 1.95 | 6.12 |
| Timeline, 300 posts | 2.56 | 1.10 | 3.25 |
| Map, 20 polygons | 1.93 | 1.70 | 1.63 |

## Writing JSON from a type

Speed, in MB per second. Higher is faster.

| Document | wiretype | yojson | jsont |
|---|--:|--:|--:|
| API answer, 5 records | 427 (417–438) | 414 (390–424) | 50.1 (48.4–51.7) |
| API answer, 50 records | 445 (432–450) | 322 (318–327) | 125 (124–127) |
| Timeline, 300 posts | 369 (364–372) | 305 (301–311) | 225 (210–227) |
| Map, 20 polygons | 122 (120–123) | 34.5 (34.0–34.8) | 72.8 (71.0–74.3) |

Memory, in words allocated per byte. Lower is better.

| Document | wiretype | yojson | jsont |
|---|--:|--:|--:|
| API answer, 5 records | 0.65 | 1.48 | 11.0 |
| API answer, 50 records | 0.61 | 1.64 | 2.75 |
| Timeline, 300 posts | 0.77 | 1.05 | 1.23 |
| Map, 20 polygons | 4.54 | 5.09 | 0.75 |

## Reading JSON as a tree

Speed, in MB per second. Higher is faster.

| Document | wiretype | yojson | jsont |
|---|--:|--:|--:|
| API answer, 50 records | 184 (169–187) | 129 (126–130) | 125 (123–126) |
| Timeline, 300 posts | 188 (184–189) | 150 (142–154) | 124 (123–126) |
| Map, 20 polygons | 150 (146–151) | 98.0 (94.9–99.6) | 96.9 (91.3–98.4) |
| Catalogue, 300 events | 154 (141–155) | 141 (132–144) | 95.3 (92.7–96.2) |

Memory, in words allocated per byte. Lower is better.

| Document | wiretype | yojson | jsont |
|---|--:|--:|--:|
| API answer, 50 records | 2.97 | 1.29 | 4.69 |
| Timeline, 300 posts | 2.43 | 0.76 | 2.43 |
| Map, 20 polygons | 1.65 | 1.09 | 2.01 |
| Catalogue, 300 events | 2.33 | 0.91 | 3.26 |

## Reading JSON that has problems

The reader goes on past each problem, so it reports all 50 at once.

Speed, in MB per second. Higher is faster.

| Document | wiretype |
|---|--:|
| Timeline, 300 posts, 50 problems | 198 (194–201) |

Memory, in words allocated per byte. Lower is better.

| Document | wiretype |
|---|--:|
| Timeline, 300 posts, 50 problems | 2.58 |

## Parsing TOML

wiretype also keeps every byte of the file, comments included, so it can write the file back as it was.

Speed, in MB per second. Higher is faster.

| Document | wiretype | toml |
|---|--:|--:|
| Manifest, 40 dependencies | 90.1 (86.2–91.4) | 56.0 (54.3–57.3) |
| API answer, 50 records | 62.1 (59.3–62.8) | 47.6 (45.0–47.9) |
| API answer, 2000 records | 42.9 (42.7–43.2) | 23.3 (22.8–23.5) |

Memory, in words allocated per byte. Lower is better.

| Document | wiretype | toml |
|---|--:|--:|
| Manifest, 40 dependencies | 6.33 | 10.3 |
| API answer, 50 records | 7.34 | 13.3 |
| API answer, 2000 records | 7.34 | 43.0 |

## Reading TOML into a type

Speed, in MB per second. Higher is faster.

| Document | wiretype |
|---|--:|
| Manifest, 40 dependencies | 76.2 (69.7–77.4) |
| API answer, 50 records | 52.8 (50.1–53.5) |
| API answer, 2000 records | 35.6 (35.0–36.1) |

Memory, in words allocated per byte. Lower is better.

| Document | wiretype |
|---|--:|
| Manifest, 40 dependencies | 8.75 |
| API answer, 50 records | 9.83 |
| API answer, 2000 records | 9.74 |

## Writing TOML

Speed, in MB per second. Higher is faster.

| Document | wiretype | toml |
|---|--:|--:|
| Manifest, 40 dependencies | 203 (191–207) | 65.5 (63.7–66.9) |
| API answer, 50 records | 220 (215–223) | 55.5 (54.2–55.9) |
| API answer, 2000 records | 97.1 (94.7–98.0) | 52.3 (51.0–52.6) |

Memory, in words allocated per byte. Lower is better.

| Document | wiretype | toml |
|---|--:|--:|
| Manifest, 40 dependencies | 2.70 | 9.27 |
| API answer, 50 records | 2.66 | 10.6 |
| API answer, 2000 records | 2.96 | 10.4 |

## Editing one value in a TOML file

Speed, in MB per second. Higher is faster.

| Document | wiretype |
|---|--:|
| Manifest, 40 dependencies | 55.8 (52.9–56.8) |
| API answer, 50 records | 44.5 (44.1–45.3) |
| API answer, 2000 records | 24.2 (23.8–24.7) |

Memory, in words allocated per byte. Lower is better.

| Document | wiretype |
|---|--:|
| Manifest, 40 dependencies | 10.7 |
| API answer, 50 records | 11.5 |
| API answer, 2000 records | 11.4 |

## Running it again

```sh
make bench
make bench ARGS='--only toml --processes 3'
```

Each run is kept under `_build/bench/`. Where samply is installed, it also
profiles each of wiretype's rows and says where its time and its memory go.
