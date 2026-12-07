(* Why a row costs what it does: where its CPU goes, from samply's profile
   of it, and what it allocates and promotes, from the GC's counters and the
   allocations Memprof samples while it runs. *)

module J = Wiretype

(* ------------------------------------------------------------------ *)
(* samply's profile: what is read of the Firefox profiler's processed format,
   and of the names samply writes beside it *)

type meta = { start_time : float [@key "startTime"] } [@@deriving wiretype]
type lib = { debug_name : string [@key "debugName"] } [@@deriving wiretype]

type frame_table = { address : int array; func : int array }
[@@deriving wiretype]

type func_table = { name : int array; resource : int option array }
[@@deriving wiretype]

type resource_table = { lib : int option array } [@@deriving wiretype]

type stack_table = { frame : int array; prefix : int option array }
[@@deriving wiretype]

type samples = {
  length : int;
  stack : int option array;
  time : float array option;
  time_deltas : float array option; [@key "timeDeltas"]
  cpu_delta : int option array option; [@key "threadCPUDelta"]
}
[@@deriving wiretype]

type thread = {
  strings : string array; [@key "stringArray"]
  frames : frame_table; [@key "frameTable"]
  funcs : func_table; [@key "funcTable"]
  resources : resource_table; [@key "resourceTable"]
  stacks : stack_table; [@key "stackTable"]
  samples : samples;
}
[@@deriving wiretype]

type profile = { meta : meta; libs : lib array; threads : thread list }
[@@deriving wiretype]

type symbol = { symbol : int } [@@deriving wiretype]

type symbols = {
  debug_name : string;
  symbol_table : symbol array;
  known_addresses : (int * int) list;
}
[@@deriving wiretype]

type names = { string_table : string array; data : symbols list }
[@@deriving wiretype]

(* ------------------------------------------------------------------ *)
(* Names *)

let split_on_string sep s =
  let n = String.length sep in
  let rec go acc start i =
    if i + n > String.length s then
      List.rev (String.sub s start (String.length s - start) :: acc)
    else if String.equal (String.sub s i n) sep then
      go (String.sub s start (i - start) :: acc) (i + n) (i + n)
    else go acc start (i + 1)
  in
  go [] 0 0

let is_digit c = Char.code c >= Char.code '0' && Char.code c <= Char.code '9'

(* An OCaml symbol, caml<Module>$<function>_<stamp>, as its module and its
   function, the compiler's stamp taken off. *)
let ocaml symbol =
  let s =
    if String.starts_with ~prefix:"_" symbol then
      String.sub symbol 1 (String.length symbol - 1)
    else symbol
  in
  if
    String.length s < 5
    || (not (String.starts_with ~prefix:"caml" s))
    || not (Char.equal (Char.uppercase_ascii s.[4]) s.[4])
  then None
  else
    match String.index_opt s '$' with
    | None -> None
    | Some i ->
        let modul = String.sub s 4 (i - 4) in
        let fn = String.sub s (i + 1) (String.length s - i - 1) in
        let fn =
          match String.rindex_opt fn '_' with
          | Some j
            when j < String.length fn - 1
                 && String.for_all is_digit
                      (String.sub fn (j + 1) (String.length fn - j - 1)) ->
              String.sub fn 0 j
          | Some _ | None -> fn
        in
        Some (modul, fn)

let function_name symbol =
  match ocaml symbol with
  | None -> symbol
  | Some (modul, fn) ->
      String.concat "." (split_on_string "__" modul)
      ^ "."
      ^ String.concat "" (String.split_on_char '$' fn)

(* The runtime's collector, by its C names: a sample whose frames reach one
   of these before any OCaml code is time the GC took from whoever
   allocated. *)
let collector =
  [
    "gc";
    "major";
    "minor";
    "sweep";
    "mark";
    "darken";
    "oldify";
    "scan_stack";
    "try_update_object_header";
  ]

(* Code that works for its caller, charged to whoever called it. *)
let through library =
  String.starts_with ~prefix:"Stdlib" library
  || String.starts_with ~prefix:"Camlinternal" library

(* Where one sample's time goes, walking out from the leaf: the GC, or the
   first OCaml library that is not the standard library's. *)
let runtime =
  [
    ("float_of_string", "reading floats");
    ("strtod", "reading floats");
    ("format_float", "writing floats");
    ("hash", "hashing");
    ("alloc", "allocating");
    ("memmove", "copying bytes");
    ("memcpy", "copying bytes");
    ("memcmp", "comparing bytes");
    ("compare", "comparing values");
    ("caml_c_call", "calling C");
  ]

let charged_to frames =
  let rec walk = function
    | [] -> (
        (* samply cannot always walk from the runtime's C back to the OCaml
           that called it; what the runtime was doing is in its frames, the
           nearest the leaf first. *)
        match
          List.find_map
            (fun (symbol, _) ->
              List.find_map
                (fun (part, doing) ->
                  if Text_search.contains symbol part then Some doing else None)
                runtime)
            frames
        with
        | Some doing -> "the runtime, " ^ doing
        | None -> "the runtime, otherwise")
    | (symbol, _) :: rest -> (
        match ocaml symbol with
        | None ->
            if List.exists (Text_search.contains symbol) collector then "the GC"
            else walk rest
        | Some (modul, _) -> (
            match split_on_string "__" modul with
            | library :: _ when through library -> walk rest
            (* dune names an executable's own modules Dune__exe__<name>. *)
            | "Dune" :: _ -> "the bench"
            | library :: _ -> library
            | [] -> modul))
  in
  walk frames

let add table key v =
  Hashtbl.replace table key
    (v +. Option.value ~default:0. (Hashtbl.find_opt table key))

let shares table =
  let total = Hashtbl.fold (fun _ v t -> t +. v) table 0. in
  Hashtbl.fold (fun k v acc -> (k, v /. Float.max total 1e-9) :: acc) table []
  |> List.sort (fun (_, a) (_, b) -> Float.compare b a)

(* Each place's share of the CPU, and each function's that a sample stopped
   in, weighted by the CPU each sample carries; of the samples taken from
   [from] to [until] alone, as the setup before the loop and the writing
   after it are not the row's. samply counts time in milliseconds since the
   epoch. *)
let breakdown ~from ~until (p : profile) (names : names) =
  let known = Hashtbl.create 16 in
  List.iter
    (fun (l : symbols) ->
      let table = Hashtbl.create 1024 in
      List.iter
        (fun (address, i) ->
          if i >= 0 && i < Array.length l.symbol_table then
            let s = l.symbol_table.(i).symbol in
            if s >= 0 && s < Array.length names.string_table then
              Hashtbl.replace table address names.string_table.(s))
        l.known_addresses;
      Hashtbl.replace known l.debug_name table)
    names.data;
  let places = Hashtbl.create 16 and functions = Hashtbl.create 64 in
  List.iter
    (fun (th : thread) ->
      let get a i = if i >= 0 && i < Array.length a then Some a.(i) else None in
      let frame i =
        let func = Option.value ~default:(-1) (get th.frames.func i) in
        let lib =
          match Option.join (get th.funcs.resource func) with
          | Some r -> (
              match Option.join (get th.resources.lib r) with
              | Some l ->
                  Option.fold ~none:"?"
                    ~some:(fun (l : lib) -> l.debug_name)
                    (get p.libs l)
              | None -> "?")
          | None -> "?"
        in
        let by_address =
          Option.bind (Hashtbl.find_opt known lib) (fun t ->
              Option.bind (get th.frames.address i) (Hashtbl.find_opt t))
        in
        match by_address with
        | Some n -> (n, lib)
        | None ->
            ( Option.bind (get th.funcs.name func) (get th.strings)
              |> Option.value ~default:"?",
              lib )
      in
      let s = th.samples in
      let ms t = Ptime.to_float_s t *. 1e3 in
      let times =
        match (s.time, s.time_deltas) with
        | Some t, _ -> t
        | None, Some d ->
            let sum = ref 0. in
            Array.map
              (fun x ->
                sum := !sum +. x;
                !sum)
              d
        | None, None -> Array.make s.length 0.
      in
      let inside i =
        let at = p.meta.start_time +. Option.value ~default:0. (get times i) in
        Float.compare at (ms from) >= 0 && Float.compare at (ms until) <= 0
      in
      for i = 0 to s.length - 1 do
        let cpu =
          match s.cpu_delta with
          | Some d -> Option.value ~default:0 (Option.join (get d i))
          | None -> 1
        in
        match Option.join (get s.stack i) with
        | Some leaf when cpu > 0 && inside i -> (
            let rec stack acc = function
              | None -> List.rev acc
              | Some k ->
                  let f = Option.value ~default:(-1) (get th.stacks.frame k) in
                  stack (frame f :: acc) (Option.join (get th.stacks.prefix k))
            in
            let frames = stack [] (Some leaf) in
            let cpu = Float.of_int cpu in
            add places (charged_to frames) cpu;
            match frames with
            | (symbol, _) :: _ -> add functions (function_name symbol) cpu
            | [] -> ())
        | Some _ | None -> ()
      done)
    p.threads;
  (shares places, shares functions)

(* A profile samply saved, and the names it wrote beside it. *)
let read_profile ~from ~until file =
  let names_file = Filename.chop_suffix file ".json.gz" ^ ".json.syms.json" in
  match
    ( Command.output [| "gzip"; "-dc"; file |],
      In_channel.with_open_bin names_file In_channel.input_all )
  with
  | exception Sys_error e -> Error e
  | Error e, _ -> Error e
  | Ok text, names_text -> (
      match
        ( J.Json.decode ~max_depth:1000 profile_shape text,
          J.Json.decode names_shape names_text )
      with
      | Ok p, Ok n -> Ok (breakdown ~from ~until p n)
      | Error ps, _ -> Error (file ^ ": " ^ J.Problem.list_to_string ps)
      | Ok _, Error ps -> Error (names_file ^ ": " ^ J.Problem.list_to_string ps)
      )

(* ------------------------------------------------------------------ *)
(* What a loop of the row allocates, as one process measures it *)

type gc = {
  minor_words : float;
  promoted_words : float;
  major_words : float;
  minor_collections : float;
  major_collections : float;
}
[@@deriving wiretype]

let gc_now () =
  let s = Gc.quick_stat () in
  {
    minor_words = Gc.minor_words ();
    promoted_words = s.promoted_words;
    major_words = s.major_words;
    minor_collections = Float.of_int s.minor_collections;
    major_collections = Float.of_int s.major_collections;
  }

(* Memprof's samples of one call stack: how many of its allocations were in
   the minor heap, how many of those were promoted, and how many were made
   in the major heap. *)
type site = { minor : int; promoted : int; major : int; stack : string }
[@@deriving wiretype]

type looped = {
  from : Ptime.t;  (** when the loop began *)
  until : Ptime.t;
  calls : int;
  before : gc;
  after : gc;
  rate : float;
  sites : site list;
}
[@@deriving wiretype]

(* One word in this many is sampled: enough samples in a second of any row,
   few enough that sampling does not slow it. *)
let rate = 1e-5

let stack_of callstack =
  match Printexc.backtrace_slots callstack with
  | None -> "(no debug information)"
  | Some slots ->
      Array.to_list slots
      |> List.filter_map (fun slot ->
          Option.map
            (fun name -> String.concat "." (split_on_string "__" name))
            (Printexc.Slot.name slot))
      |> List.filteri (fun i _ -> i < 12)
      |> String.concat " < "

let loop ~enough run =
  let counts = Hashtbl.create 64 in
  let count stack pick n =
    let minor, promoted, major =
      Option.value ~default:(0, 0, 0) (Hashtbl.find_opt counts stack)
    in
    Hashtbl.replace counts stack (pick (minor, promoted, major) n)
  in
  let tracker =
    {
      Gc.Memprof.null_tracker with
      alloc_minor =
        (fun (info : Gc.Memprof.allocation) ->
          let stack = stack_of info.callstack in
          count stack (fun (m, p, j) n -> (m + n, p, j)) info.n_samples;
          Some (stack, info.n_samples));
      promote =
        (fun (stack, n) ->
          count stack (fun (m, p, j) n -> (m, p + n, j)) n;
          None);
      alloc_major =
        (fun (info : Gc.Memprof.allocation) ->
          count (stack_of info.callstack)
            (fun (m, p, j) n -> (m, p, j + n))
            info.n_samples;
          None);
    }
  in
  run ();
  let clock = Mtime_clock.counter () in
  let before = gc_now () in
  let profile =
    Gc.Memprof.start ~sampling_rate:rate ~callstack_size:32 tracker
  in
  let rec go n =
    run ();
    if Mtime.Span.compare (Mtime_clock.count clock) enough < 0 then go (n + 1)
    else n
  in
  let from = Ptime_clock.now () in
  let calls = go 1 in
  let until = Ptime_clock.now () in
  Gc.Memprof.stop ();
  ignore (profile : Gc.Memprof.t);
  let after = gc_now () in
  {
    from;
    until;
    calls;
    before;
    after;
    rate;
    sites =
      Hashtbl.fold
        (fun stack (minor, promoted, major) acc ->
          { minor; promoted; major; stack } :: acc)
        counts [];
  }

(* ------------------------------------------------------------------ *)
(* The row's why, per call *)

type share = { name : string; share : float } [@@deriving wiretype]

type asked = { by : string; words : float; promoted : float; stack : string }
[@@deriving wiretype]

type t = {
  gc : gc;  (** per call *)
  places : share list;
  functions : share list;
  allocates : asked list;  (** the most words a call first *)
  promotes : asked list;  (** the most words a call promotes first *)
  profile : string option;  (** the file samply wrote, to open in its viewer *)
}
[@@deriving wiretype]

(* The first frame that is neither the standard library's nor the bench's:
   whoever asked for the words, rather than the Buffer that made them. *)
let asked_by stack =
  let frames = split_on_string " < " stack in
  match
    List.find_opt
      (fun f ->
        not
          (String.starts_with ~prefix:"Stdlib" f
          || String.starts_with ~prefix:"Camlinternal" f
          || String.starts_with ~prefix:"Dune.exe" f))
      frames
  with
  | Some f -> f
  | None -> Option.value ~default:stack (List.find_opt (fun _ -> true) frames)

let first n l = List.filteri (fun i _ -> i < n) l

let of_loop (l : looped) ~cpu ~profile =
  let calls = Float.of_int (Int.max 1 l.calls) in
  let per f = (f l.after -. f l.before) /. calls in
  let words_per_sample = 1. /. l.rate /. calls in
  let groups = Hashtbl.create 64 in
  List.iter
    (fun (s : site) ->
      let by = asked_by s.stack in
      let words, promoted, best, best_stack =
        Option.value ~default:(0., 0., -1., "") (Hashtbl.find_opt groups by)
      in
      let all = Float.of_int (s.minor + s.major) in
      let best, best_stack =
        if Float.compare all best > 0 then (all, s.stack) else (best, best_stack)
      in
      Hashtbl.replace groups by
        ( words +. (all *. words_per_sample),
          promoted +. (Float.of_int s.promoted *. words_per_sample),
          best,
          best_stack ))
    l.sites;
  let asked =
    Hashtbl.fold
      (fun by (words, promoted, _, stack) acc ->
        { by; words; promoted; stack } :: acc)
      groups []
  in
  let places, functions =
    match cpu with Some (p, f) -> (p, f) | None -> ([], [])
  in
  let named = List.map (fun (name, share) -> { name; share }) in
  {
    gc =
      {
        minor_words = per (fun g -> g.minor_words);
        promoted_words = per (fun g -> g.promoted_words);
        major_words = per (fun g -> g.major_words);
        minor_collections = per (fun g -> g.minor_collections);
        major_collections = per (fun g -> g.major_collections);
      };
    places = named places;
    functions = first 15 (named functions);
    allocates =
      first 10
        (List.sort (fun (a : asked) b -> Float.compare b.words a.words) asked);
    promotes =
      first 5
        (List.sort
           (fun (a : asked) b -> Float.compare b.promoted a.promoted)
           (List.filter
              (fun (a : asked) -> Float.compare a.promoted 0. > 0)
              asked));
    profile;
  }
