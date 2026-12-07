(* A TOML document read by a description, walked over its parsed tree, as
   JSON's reader reads JSON.

   Its documents, a page for each part: [$(opam var wiretype:doc)/llms.txt]. *)

val run :
  max_depth:int ->
  max_problems:int ->
  'a Shape.t ->
  Toml_tree.t ->
  ('a, Problem.t list) result
(** As {!Wiretype.Toml.decode} says, of a document already parsed. *)

val node : 'a Shape.t -> text:string -> Toml_tree.node -> 'a option
(** One node of the document whose text is [text], read by the description: none
    where the description finds any problem with it. *)
