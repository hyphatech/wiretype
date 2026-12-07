(* How fast wiretype reads and writes JSON and TOML, what each allocates, and
   why, beside the libraries that do the same work.

   [bench] measures every row in separate processes, each by bechamel; then
   runs each of wiretype's rows once more, under samply where it is
   installed, with the GC's counters read and its allocations sampled. It
   writes the run and the profiles into a directory, and its tables and
   findings to the standard output; [bench table DIR] draws them again from
   the run alone. *)

module J = Wiretype
module B = Bechamel
module R = Rows

let usage =
  "bench [--processes N] [--quota-ms N] [--profile-ms N] [--only TEXT] [--out \
   DIR]\n\
   bench table DIR"

let quit fmt =
  Printf.ksprintf
    (fun s ->
      prerr_endline s;
      exit 2)
    fmt

let rows ~only =
  let all =
    match R.all () with
    | rows -> rows
    | exception R.Different why -> quit "Not the same work: %s" why
  in
  match only with
  | None -> all
  | Some part -> (
      match
        List.filter
          (fun (r : R.t) ->
            Text_search.contains
              (String.lowercase_ascii
                 (String.concat " "
                    [ R.title r.group; r.document; R.library_name r.library ]))
              (String.lowercase_ascii part))
          all
      with
      | [] -> quit "No row's group, document or library holds %S." part
      | rows -> rows)

let ms_of span = Int64.to_int (Mtime.Span.to_uint64_ns span) / 1_000_000

let output argv =
  match Command.output argv with Ok text -> text | Error e -> quit "%s." e

let write file text =
  match
    Out_channel.with_open_bin file (fun c -> Out_channel.output_string c text)
  with
  | () -> ()
  | exception Sys_error e -> quit "%s" e

let read file =
  match In_channel.with_open_bin file In_channel.input_all with
  | text -> text
  | exception Sys_error e -> quit "%s" e

let rec mkdir dir =
  if not (Sys.file_exists dir) then (
    mkdir (Filename.dirname dir);
    match Unix.mkdir dir 0o755 with
    | () -> ()
    | exception Unix.Unix_error (Unix.EEXIST, _, _) -> ()
    | exception Unix.Unix_error (e, _, _) ->
        quit "%s: %s" dir (Unix.error_message e))

(* ------------------------------------------------------------------ *)
(* One process: every row, by bechamel *)

let clock = B.Toolkit.Instance.monotonic_clock

(* bechamel's allocation counters move only when the minor heap is
   collected, so a batch of short calls often counts none on OCaml 5. What a
   call allocates does not vary, so it is counted exactly instead: the minor
   heap's words, and the major heap's less what was promoted into it, over
   as many calls as take a twentieth of a second. *)
let allocated run =
  run ();
  let enough = Mtime.Span.(50 * ms) in
  let clock = Mtime_clock.counter () in
  let minor = Gc.minor_words () and before = Gc.quick_stat () in
  let rec go n =
    run ();
    if Mtime.Span.compare (Mtime_clock.count clock) enough < 0 then go (n + 1)
    else n
  in
  let n = Float.of_int (go 1) in
  let after = Gc.quick_stat () in
  let direct (s : Gc.stat) = s.major_words -. s.promoted_words in
  ( (Gc.minor_words () -. minor) /. n,
    Float.max 0. ((direct after -. direct before) /. n) )

let measure ~quota rows =
  let cfg =
    B.Benchmark.cfg ~limit:2000
      ~quota:(B.Time.second (Mtime.Span.to_float_ns quota /. 1e9))
      ~stabilize:true ()
  in
  let ols =
    B.Analyze.ols ~bootstrap:0 ~r_square:true ~predictors:[| B.Measure.run |]
  in
  List.mapi
    (fun index (row : R.t) ->
      let test = B.Test.make ~name:row.document (B.Staged.stage row.run) in
      let raw = B.Benchmark.all cfg [ clock ] test in
      (* bechamel gives NaN, too, where too few batches draw no line. *)
      let finite = function
        | Some x when Float.is_finite x -> Some x
        | Some _ | None -> None
      in
      let fit instance =
        Hashtbl.fold
          (fun _ r acc ->
            match B.Analyze.OLS.estimates r with
            | Some (x :: _) ->
                (finite (Some x), finite (B.Analyze.OLS.r_square r))
            | Some [] | None -> acc)
          (B.Analyze.all ols instance raw)
          (None, None)
      in
      let ns, r_square = fit clock in
      let minor_words, major_words = allocated row.run in
      { Report.index; ns; minor_words; major_words; r_square })
    rows

(* ------------------------------------------------------------------ *)
(* Why: each of wiretype's rows once more, profiled *)

let samply () =
  match Command.output [| "samply"; "--version" |] with
  | Ok text when not (String.equal (String.trim text) "") ->
      Some (String.trim text)
  | Ok _ | Error _ -> None

let why ~exe ~dir ~profiler ~profile ~only index (row : R.t) =
  let base = Filename.concat dir (Printf.sprintf "%02d" index) in
  let looped = base ^ ".loop.json" and recorded = base ^ ".json.gz" in
  let own =
    [
      exe;
      "profile";
      string_of_int index;
      "--profile-ms";
      string_of_int (ms_of profile);
      "--to";
      looped;
    ]
    @ match only with Some o -> [ "--only"; o ] | None -> []
  in
  let argv =
    match profiler with
    | Some _ ->
        [
          "samply";
          "record";
          "--save-only";
          "--unstable-presymbolicate";
          "-o";
          recorded;
          "--";
        ]
        @ own
    | None -> own
  in
  ignore (output (Array.of_list argv) : string);
  match J.Json.decode Why.looped_shape (read looped) with
  | Error ps -> quit "%s: %s" looped (J.Problem.list_to_string ps)
  | Ok l ->
      Sys.remove looped;
      let named = R.title row.group ^ ", " ^ row.document in
      let w =
        match profiler with
        | None -> Why.of_loop l ~cpu:None ~profile:None
        | Some _ -> (
            match Why.read_profile ~from:l.from ~until:l.until recorded with
            | Ok cpu -> Why.of_loop l ~cpu:(Some cpu) ~profile:(Some recorded)
            | Error e ->
                Printf.eprintf
                  "The profile of %s is unread, so its time is not broken \
                   down: %s\n\
                   %!"
                  named e;
                Why.of_loop l ~cpu:None ~profile:(Some recorded))
      in
      Printf.eprintf "profiled %s\n%!" named;
      w

(* ------------------------------------------------------------------ *)
(* A run: the processes, then their figures together *)

let processes_of ~exe ~quota ~only =
  let argv =
    Array.of_list
      ([ exe; "one"; "--quota-ms"; string_of_int (ms_of quota) ]
      @ match only with Some o -> [ "--only"; o ] | None -> [])
  in
  fun () ->
    match J.Json.decode (J.list Report.measurement_shape) (output argv) with
    | Ok ms -> ms
    | Error ps -> quit "A process wrote %s" (J.Problem.list_to_string ps)

let run ~processes ~quota ~profile ~only ~out =
  let machine = Machine.now () in
  let profiler = samply () in
  let rows = rows ~only in
  let exe = Sys.executable_name in
  let one = processes_of ~exe ~quota ~only in
  let all =
    List.init processes (fun i ->
        Printf.eprintf "process %d of %d, %d rows\n%!" (i + 1) processes
          (List.length rows);
        one ())
  in
  mkdir out;
  let profiles = Filename.concat out "profiles" in
  mkdir profiles;
  let run_of results =
    {
      Report.date = Ptime_clock.now ();
      commit = Machine.commit ();
      ocaml = Sys.ocaml_version;
      flambda = Build_info.flambda;
      minor_heap_words = (Gc.get ()).minor_heap_size;
      libraries =
        List.map
          (fun (name, version) ->
            ( name,
              if String.equal version "" then Machine.installed name
              else version ))
          Build_info.libraries;
      profiler;
      machine;
      processes;
      quota;
      profile;
      results;
    }
  in
  let save run =
    match J.Json.encode ~indent:2 Report.run_shape run with
    | Ok text -> write (Filename.concat out "run.json") text
    | Error u -> quit "The run is unwritable: %s" (J.Unwritable.to_string u)
  in
  (* Saved before the profiles are taken, so a profile that fails loses
     none of the processes' figures. *)
  let measured =
    List.mapi
      (fun index (row : R.t) ->
        ( row,
          Report.result row ~why:None
            (List.concat_map
               (List.filter (fun (m : Report.measurement) -> m.index = index))
               all) ))
      rows
  in
  save (run_of (List.map snd measured));
  let run =
    run_of
      (List.mapi
         (fun index ((row : R.t), (r : Report.result)) ->
           if R.same_library row.library Wiretype then
             {
               r with
               why =
                 Some
                   (why ~exe ~dir:profiles ~profiler ~profile ~only index row);
             }
           else r)
         measured)
  in
  save run;
  print_string (Report.table run);
  Printf.eprintf "The run is in %s; bench table %s draws it again.\n" out out

let table dir =
  let file = Filename.concat dir "run.json" in
  match J.Json.decode Report.run_shape (read file) with
  | Ok run -> print_string (Report.table run)
  | Error ps -> quit "%s: %s" file (J.Problem.list_to_string ps)

(* ------------------------------------------------------------------ *)

let () =
  let processes = ref 10
  and quota_ms = ref 500
  and profile_ms = ref 1000
  and only = ref None
  and out = ref None
  and target = ref "" in
  let options =
    [
      ("--processes", Arg.Set_int processes, "N  how many processes (10)");
      ( "--quota-ms",
        Arg.Set_int quota_ms,
        "N  how long each row is measured in each (500)" );
      ( "--profile-ms",
        Arg.Set_int profile_ms,
        "N  how long each of wiretype's rows is profiled (1000)" );
      ( "--only",
        Arg.String (fun s -> only := Some s),
        "TEXT  the rows whose group, document or library holds it" );
      ( "--out",
        Arg.String (fun s -> out := Some s),
        "DIR  where the run and its profiles are written (_build/bench/<its \
         time>)" );
      ("--to", Arg.Set_string target, "FILE  where a profiled loop is written");
    ]
  in
  let span n = Mtime.Span.(n * ms) in
  let parse_from i =
    Arg.current := i;
    Arg.parse options (fun _ -> quit "%s" usage) usage;
    List.iter
      (fun (name, n) ->
        if n < 1 then quit "%s is %d, and must be 1 or more." name n)
      [
        ("--processes", !processes);
        ("--quota-ms", !quota_ms);
        ("--profile-ms", !profile_ms);
      ]
  in
  match Array.to_list Sys.argv with
  | _ :: "table" :: [ dir ] -> table dir
  | _ :: "one" :: _ -> (
      parse_from 1;
      match
        J.Json.encode
          (J.list Report.measurement_shape)
          (measure ~quota:(span !quota_ms) (rows ~only:!only))
      with
      | Ok text -> print_string text
      | Error u -> quit "%s" (J.Unwritable.to_string u))
  | _ :: "profile" :: index :: _ -> (
      parse_from 2;
      match
        Option.bind (int_of_string_opt index) (fun i ->
            List.find_opt
              (fun _ -> true)
              (List.filteri (fun j _ -> j = i) (rows ~only:!only)))
      with
      | None -> quit "No row %s." index
      | Some (row : R.t) -> (
          match
            J.Json.encode Why.looped_shape
              (Why.loop ~enough:(span !profile_ms) row.run)
          with
          | Ok text -> write !target text
          | Error u -> quit "%s" (J.Unwritable.to_string u)))
  | _ ->
      parse_from 0;
      let out =
        match !out with
        | Some dir -> dir
        | None ->
            (* A run of its own, so the one before a change is still there
               to be drawn beside the one after it. *)
            let (y, mo, d), ((h, mi, s), _) =
              Ptime.to_date_time (Ptime_clock.now ())
            in
            Printf.sprintf "_build/bench/%04d-%02d-%02d-%02d%02d%02d" y mo d h
              mi s
      in
      run ~processes:!processes ~quota:(span !quota_ms)
        ~profile:(span !profile_ms) ~only:!only ~out
