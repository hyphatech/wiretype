(* A run's figures, kept as a file, and the tables and findings drawn from
   it alone. *)

module R = Rows

(* One row as one process measured it: bechamel's line through batches of
   growing length, its slope a call's cost, r² how well the line fits --
   none where too short a quota gave it too few batches to draw one; and
   the words a call allocates, counted exactly. *)
type measurement = {
  index : int;
  ns : float option;
  minor_words : float;
  major_words : float;
  r_square : float option;
}
[@@deriving wiretype]

type bounds = { low : float; high : float } [@@deriving wiretype]
type figure = { median : float; interval : bounds option } [@@deriving wiretype]

type result = {
  group : R.group;
  document : string;
  library : R.library;
  bytes : int;
  ns : figure option;  (** none where no process drew a line *)
  words : float;  (** minor and major, per call, the processes' median *)
  r_square : float option;  (** the least of the processes' *)
  why : Why.t option;  (** wiretype's rows alone *)
}
[@@deriving wiretype]

type run = {
  date : Ptime.t;
  commit : string;
  ocaml : string;
  flambda : bool;
  minor_heap_words : int;
  libraries : (string * string) list; [@dict]
  profiler : string option;
  machine : Machine.t;
  processes : int;
  quota : Mtime.Span.t;
  profile : Mtime.Span.t;
  results : result list;
}
[@@deriving wiretype]

let median xs =
  match List.sort Float.compare xs with
  | [] -> Float.nan
  | sorted ->
      let a = Array.of_list sorted in
      let n = Array.length a in
      if n mod 2 = 1 then a.(n / 2) else (a.((n / 2) - 1) +. a.(n / 2)) /. 2.

(* The 95% interval of the median by the bootstrap: the median of ten
   thousand resamples, their 2.5th and 97.5th percentiles; from five
   processes on, since fewer have too few distinct resamples. Seeded, so a
   report drawn again is drawn the same. *)
let resamples = 10_000

let interval xs =
  let n = List.length xs in
  if n < 5 then None
  else
    let a = Array.of_list xs in
    let state = Random.State.make [| 42 |] in
    let medians =
      Array.init resamples (fun _ ->
          median (List.init n (fun _ -> a.(Random.State.int state n))))
    in
    Array.sort Float.compare medians;
    let at q =
      medians.(Int.min (resamples - 1)
                 (Float.to_int (q *. Float.of_int resamples)))
    in
    Some { low = at 0.025; high = at 0.975 }

let figure xs = { median = median xs; interval = interval xs }

let result (row : R.t) ~why (ms : measurement list) =
  {
    group = row.group;
    document = row.document;
    library = row.library;
    bytes = row.bytes;
    ns =
      (match List.filter_map (fun (m : measurement) -> m.ns) ms with
      | [] -> None
      | slopes -> Some (figure slopes));
    words =
      median
        (List.map (fun (m : measurement) -> m.minor_words +. m.major_words) ms);
    r_square =
      List.fold_left
        (fun least (m : measurement) ->
          match (least, m.r_square) with
          | Some l, Some r -> Some (Float.min l r)
          | None, r | r, None -> r)
        None ms;
    why;
  }

(* ------------------------------------------------------------------ *)
(* The tables *)

let speed bytes ns = Float.of_int bytes /. ns *. 1e3

let number x =
  if Float.is_nan x then "–"
  else if Float.compare x 100. >= 0 then Printf.sprintf "%.0f" x
  else if Float.compare x 10. >= 0 then Printf.sprintf "%.1f" x
  else Printf.sprintf "%.2f" x

let speed_cell (r : result) =
  match r.ns with
  | None -> number Float.nan
  | Some ns -> (
      let mb = speed r.bytes ns.median in
      match ns.interval with
      | Some { low; high } ->
          Printf.sprintf "%s (%s–%s)" (number mb)
            (number (speed r.bytes high))
            (number (speed r.bytes low))
      | None -> number mb)

let words_cell (r : result) = number (r.words /. Float.of_int r.bytes)

let header (run : run) =
  let m = run.machine in
  let power =
    match m.power with
    | Mains -> "on mains"
    | Battery -> "on battery"
    | Unknown -> "on an unknown power source"
  in
  let low_power =
    match m.low_power_mode with
    | Some true -> ", in Low Power Mode"
    | Some false | None -> ""
  in
  String.concat "\n"
    [
      Printf.sprintf "Measured %s, wiretype at %s."
        (Ptime.to_rfc3339 ~frac_s:0 run.date)
        run.commit;
      Printf.sprintf
        "%s, %d cores, %s, %s%s; other processes kept %.0f%% of a core busy as \
         it began."
        m.chip m.cores m.os power low_power m.others_busy;
      Printf.sprintf "OCaml %s%s, the release profile. %s." run.ocaml
        (if run.flambda then " with flambda" else ", no flambda")
        (String.concat ", "
           (List.map (fun (l, v) -> l ^ " " ^ v) run.libraries));
      Printf.sprintf
        "Each figure is the median of %d processes, each fitting a line \
         through %s of calls per row; in brackets, its 95%% interval."
        run.processes
        (Format.asprintf "%a" Mtime.Span.pp run.quota);
      Printf.sprintf
        "Each of wiretype's rows then ran for %s more, %s, with the GC's \
         counters read and one allocated word in %.0f sampled; the minor heap \
         is %d words."
        (Format.asprintf "%a" Mtime.Span.pp run.profile)
        (match run.profiler with
        | Some p -> "under " ^ p
        | None -> "with no CPU profiler, as samply is not installed")
        (1. /. Why.rate) run.minor_heap_words;
    ]

(* ------------------------------------------------------------------ *)
(* The findings: why each of wiretype's rows costs what it does, and what
   the rows have in common *)

let percent x = Printf.sprintf "%.0f%%" (100. *. x)

(* A function's or a site's name without the library's, which every one of
   these has. *)
let short name =
  match String.index_opt name '.' with
  | Some i when String.equal (String.sub name 0 i) "Wiretype" ->
      String.sub name (i + 1) (String.length name - i - 1)
  | Some _ | None -> name

let first n l = List.filteri (fun i _ -> i < n) l

let every per =
  if Float.compare per 0. <= 0 then "never"
  else Printf.sprintf "every %s calls" (number (1. /. per))

(* Each name's mean share across the rows, the rows where it has none
   counted as nought, the largest first, with the row it is largest in. *)
let across rows shares =
  let table = Hashtbl.create 64 in
  List.iter
    (fun (r : result) ->
      List.iter
        (fun (name, share) ->
          let sum, best, where =
            Option.value ~default:(0., 0., "") (Hashtbl.find_opt table name)
          in
          let best, where =
            if Float.compare share best > 0 then
              (share, R.title r.group ^ ", " ^ r.document)
            else (best, where)
          in
          Hashtbl.replace table name (sum +. share, best, where))
        (shares r))
    rows;
  let n = Float.of_int (Int.max 1 (List.length rows)) in
  Hashtbl.fold
    (fun name (sum, best, where) acc -> (name, sum /. n, best, where) :: acc)
    table []
  |> List.sort (fun (_, a, _, _) (_, b, _, _) -> Float.compare b a)

let findings line (run : run) =
  let profiled =
    List.filter_map
      (fun (r : result) -> Option.map (fun w -> (r, w)) r.why)
      run.results
  in
  match profiled with
  | [] -> ()
  | _ :: _ ->
      line "";
      line "## Why: where wiretype's time and words go";
      List.iter
        (fun ((r : result), (w : Why.t)) ->
          line "";
          line (Printf.sprintf "### %s, %s" (R.title r.group) r.document);
          line "";
          line
            (Printf.sprintf
               "%s µs a call; %s words a call, %s of them promoted to the \
                major heap; a minor collection %s, a major one %s."
               (number
                  (match r.ns with
                  | Some ns -> ns.median /. 1e3
                  | None -> Float.nan))
               (number
                  (w.gc.minor_words +. w.gc.major_words -. w.gc.promoted_words))
               (number w.gc.promoted_words)
               (every w.gc.minor_collections)
               (every w.gc.major_collections));
          (match w.places with
          | [] -> ()
          | places ->
              line
                ("- Time: "
                ^ String.concat ", "
                    (List.map
                       (fun (p : Why.share) -> p.name ^ " " ^ percent p.share)
                       (List.filter
                          (fun (p : Why.share) ->
                            Float.compare p.share 0.01 >= 0)
                          places))
                ^ "."));
          (match w.functions with
          | [] -> ()
          | fs ->
              line
                ("- Where it stops: "
                ^ String.concat ", "
                    (List.map
                       (fun (f : Why.share) ->
                         short f.name ^ " " ^ percent f.share)
                       (first 8 fs))
                ^ "."));
          let total =
            List.fold_left
              (fun t (a : Why.asked) -> t +. a.words)
              0. w.allocates
          in
          (match w.allocates with
          | [] -> ()
          | asked ->
              line
                ("- What allocates, words a call: "
                ^ String.concat ", "
                    (List.map
                       (fun (a : Why.asked) ->
                         Printf.sprintf "%s %s (%s)" (short a.by)
                           (number a.words)
                           (percent (a.words /. Float.max total 1e-9)))
                       (first 6 asked))
                ^ "."));
          (match w.promotes with
          | [] -> ()
          | promoted ->
              line
                ("- What is promoted, words a call: "
                ^ String.concat ", "
                    (List.map
                       (fun (a : Why.asked) ->
                         Printf.sprintf "%s %s" (short a.by) (number a.promoted))
                       (first 3 promoted))
                ^ "."));
          Option.iter
            (fun p -> line ("- Its profile: `samply load " ^ p ^ "`."))
            w.profile)
        profiled;
      let rows = List.map fst profiled in
      let why_of (r : result) =
        Option.value
          ~default:
            {
              Why.gc =
                {
                  minor_words = 0.;
                  promoted_words = 0.;
                  major_words = 0.;
                  minor_collections = 0.;
                  major_collections = 0.;
                };
              places = [];
              functions = [];
              allocates = [];
              promotes = [];
              profile = None;
            }
          r.why
      in
      line "";
      line "## Bottlenecks, across wiretype's rows";
      line "";
      line
        (Printf.sprintf
           "Each figure is a name's mean share across the %d rows profiled, \
            and in brackets the row it is largest in."
           (List.length rows));
      let list title shares n =
        match first n (across rows shares) with
        | [] -> ()
        | top ->
            line "";
            line title;
            line "";
            List.iter
              (fun (name, mean, best, where) ->
                line
                  (Printf.sprintf "- %s: %s (%s in %s)" (short name)
                     (percent mean) (percent best) where))
              top
      in
      list "Where the time goes:"
        (fun r ->
          List.map (fun (p : Why.share) -> (p.name, p.share)) (why_of r).places)
        5;
      list "The functions the time is spent in:"
        (fun r ->
          List.map
            (fun (f : Why.share) -> (f.name, f.share))
            (why_of r).functions)
        12;
      list "What asks for the words:"
        (fun r ->
          let w = why_of r in
          let total =
            List.fold_left
              (fun t (a : Why.asked) -> t +. a.words)
              0. w.allocates
          in
          List.map
            (fun (a : Why.asked) -> (a.by, a.words /. Float.max total 1e-9))
            w.allocates)
        10;
      list
        "What is promoted to the major heap, as a share of the words allocated:"
        (fun r ->
          let w = why_of r in
          let words = Float.max (w.gc.minor_words +. w.gc.major_words) 1e-9 in
          List.map
            (fun (a : Why.asked) -> (a.by, a.promoted /. words))
            w.promotes)
        5

let table (run : run) =
  let b = Buffer.create 4096 in
  let line s =
    Buffer.add_string b s;
    Buffer.add_char b '\n'
  in
  line (header run);
  List.iter
    (fun group ->
      let rows =
        List.filter (fun (r : result) -> R.same_group r.group group) run.results
      in
      match rows with
      | [] -> ()
      | _ :: _ ->
          let libraries =
            List.filter
              (fun l ->
                List.exists
                  (fun (r : result) -> R.same_library r.library l)
                  rows)
              [ R.Wiretype; Yojson; Jsont; Toml ]
          in
          let documents =
            List.fold_left
              (fun ds (r : result) ->
                if List.exists (String.equal r.document) ds then ds
                else ds @ [ r.document ])
              [] rows
          in
          let cell document library f =
            match
              List.find_opt
                (fun (r : result) ->
                  String.equal r.document document
                  && R.same_library r.library library)
                rows
            with
            | Some r -> f r
            | None -> ""
          in
          let grid unit f =
            line "";
            line
              ("| " ^ unit ^ " | "
              ^ String.concat " | " (List.map R.library_name libraries)
              ^ " |");
            line
              ("|---|" ^ String.concat "" (List.map (fun _ -> "--:|") libraries));
            List.iter
              (fun d ->
                line
                  ("| " ^ d ^ " | "
                  ^ String.concat " | "
                      (List.map (fun l -> cell d l f) libraries)
                  ^ " |"))
              documents
          in
          line "";
          line ("## " ^ R.title group);
          grid "MB/s" speed_cell;
          grid "words a byte" words_cell)
    R.groups;
  findings line run;
  Buffer.contents b
