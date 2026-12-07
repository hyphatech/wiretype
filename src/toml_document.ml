type t = Toml_tree.t

let parse ?max_depth text = Toml_tree.parse ?max_depth ~unheld:Refused text
let to_string (t : t) = t.text

(* What Toml_edit writes is TOML its tests hold it to; were it not, or were
   its edits to cross, the value is refused rather than the document
   broken. *)
let unwritten =
  {
    Unwritable.at = [];
    code = Unwritable.Unspellable;
    message = "This value could not be written into this document.";
  }

let write shape (t : t) v =
  match Toml_write.tree ~defaults:true shape v with
  | Error u -> Error u
  | Ok n -> (
      match Toml_edit.run t n with
      | None -> Error unwritten
      | Some text -> (
          match
            Toml_tree.parse ~max_depth:Toml_tree.deepest ~unheld:Refused text
          with
          | Ok t -> Ok t
          | Error _ -> Error unwritten))
