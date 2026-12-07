(* Whether [part] is somewhere in [text]: the whole of it, from any byte. *)
let contains text part =
  let n = String.length part and m = String.length text in
  let rec at i =
    i + n <= m && (String.equal (String.sub text i n) part || at (i + 1))
  in
  n = 0 || at 0
