---
title: What it does not do
description: "What wiretype leaves to other libraries."
---

wiretype describes JSON and TOML, reads them and writes them. These it leaves to
something else:

- Keep members an object does not describe in the value it reads. Such a
  member is skipped, or, with `Object.error_unknown`, a problem. Only
  `Toml.Document.write` keeps one, in the file it edits.
- Read a document as it arrives, or one larger than memory.
- Write a 64-bit integer as a string. An integer past 2^53 is one a
  JavaScript client cannot hold exactly. An id that may be larger
  travels as text, through
  [a kind of your own](/wiretype/guide/by-hand/#kinds-of-your-own).
- Query or edit a `Value.t` by path. `Value.find` is one member of an
  object.
