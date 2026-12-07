(* The rows' own shapes, which every runner reads them by: the server's
   suites through wiretype, and the browser's through the module printed
   from these. The Zod rows read kinds.json by TypeScript's import. *)

module J = Wiretype

type problem = { at : string; code : string }

let problem =
  J.Object.map ~kind:"row problem" (fun at code -> { at; code })
  |> J.Object.mem "at" J.string ~enc:(fun p -> p.at)
  |> J.Object.mem "code" J.string ~enc:(fun p -> p.code)
  |> J.Object.finish

(* A document a shape reads, the problems the server finds in it, what it
   writes back where that is not the text, and the browser's own where it
   is the looser. *)
type shape_row = {
  shape : string;
  text : string;
  problems : problem list;
  written : string option;
  melange : problem list option;
  melange_written : string option;
}

let shape_row =
  J.Object.map ~kind:"shape row"
    (fun shape text problems written melange melange_written ->
      { shape; text; problems; written; melange; melange_written })
  |> J.Object.mem "shape" J.string ~enc:(fun r -> r.shape)
  |> J.Object.mem "text" J.string ~enc:(fun r -> r.text)
  |> J.Object.mem "problems" (J.list problem) ~absent:[] ~enc:(fun r ->
      r.problems)
  |> J.Object.opt_mem "written" J.string ~enc:(fun r -> r.written)
  |> J.Object.opt_mem "melange" (J.list problem) ~enc:(fun r -> r.melange)
  |> J.Object.opt_mem "melange_written" J.string ~enc:(fun r ->
      r.melange_written)
  |> J.Object.error_unknown |> J.Object.finish

let shape_rows = J.list shape_row

(* A string a kind reads or refuses: whether the server takes it, whether
   the browser's Zod check does -- left out where it is the server's
   answer, and null where the browser's runtime decides it -- and the
   printed module's, where it differs from Zod's. [zod] is any JSON, so the
   browser tells null from left out, as a description of a boolean that may
   be null would not let it. *)
type kind_row = {
  text : string;
  server : bool;
  zod : J.Value.t option;
  melange : bool option;
}

let kind_row =
  J.Object.map ~kind:"kind row" (fun text server zod melange ->
      { text; server; zod; melange })
  |> J.Object.mem "text" J.string ~enc:(fun r -> r.text)
  |> J.Object.mem "server" J.bool ~enc:(fun r -> r.server)
  |> J.Object.mem "zod"
       (J.map ~parse:Option.some
          ~print:(Option.value ~default:J.Value.Null)
          J.Value.shape)
       ~absent:None
       ~enc:(fun r -> r.zod)
  |> J.Object.opt_mem "melange" J.bool ~enc:(fun r -> r.melange)
  |> J.Object.error_unknown |> J.Object.finish

let kind_rows = J.dict ~key:J.string ~value:(J.list kind_row) ()
