(* A value's tree written into a document, changing only what changed.

   Its documents, a page for each part: [$(opam var wiretype:doc)/llms.txt]. *)

val run : Toml_tree.t -> Toml_write.table -> string option
(** The document's text with the value written into it; [None] where two edits
    would cross, which the tests hold never to happen. *)
