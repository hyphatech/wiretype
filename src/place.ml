module P = Problem

(* Counted in one walk of the text up to the last place, for the problems
   there are, so a document that reads pays nothing for it; a column counts
   the bytes that start a character in UTF-8. A walk may begin at the start
   of a line further on, for a text read a line at a time. *)
let locate_from s ~from ~line:first problems =
  let offsets =
    List.sort_uniq Int.compare
      (List.filter_map
         (fun (p : P.t) -> Option.map (fun (pl : P.place) -> pl.offset) p.place)
         problems)
  in
  let found = Hashtbl.create (List.length offsets) in
  let len = String.length s in
  let rec walk i line column = function
    | [] -> ()
    | o :: rest when o <= i ->
        Hashtbl.replace found o (line, column);
        walk i line column rest
    | offsets when i >= len ->
        List.iter (fun o -> Hashtbl.replace found o (line, column)) offsets
    | offsets -> (
        match String.unsafe_get s i with
        | '\n' -> walk (i + 1) (line + 1) 1 offsets
        | '\r' when i + 1 < len && Char.equal (String.unsafe_get s (i + 1)) '\n'
          ->
            walk (i + 1) line column offsets
        | '\r' -> walk (i + 1) (line + 1) 1 offsets
        | c when Char.code c land 0xC0 = 0x80 ->
            walk (i + 1) line column offsets
        | _ -> walk (i + 1) line (column + 1) offsets)
  in
  walk from first 1 offsets;
  List.map
    (fun (p : P.t) ->
      match p.place with
      | None -> p
      | Some pl -> (
          match Hashtbl.find_opt found pl.offset with
          | Some (line, column) ->
              { p with place = Some { pl with line; column } }
          (* Every offset was walked to, above. *)
          | None -> p))
    problems

let locate s problems = locate_from s ~from:0 ~line:1 problems
