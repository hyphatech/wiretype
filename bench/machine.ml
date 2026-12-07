(* What a run was measured on, recorded beside its figures: a figure is a
   fact about one machine on one day, and says nothing without them. *)

type power = Mains | Battery | Unknown [@@deriving wiretype]

type t = {
  chip : string;
  cores : int;
  os : string;
  power : power;
  low_power_mode : bool option;
  others_busy : float;
      (** how many cores the other processes kept busy as the run began, in
          hundredths of one *)
}
[@@deriving wiretype]

let linux = Sys.file_exists "/proc/self/stat"

(* A command's output, or nothing where it cannot run. *)
let out argv =
  match Command.output argv with Ok text -> String.trim text | Error _ -> ""

let lines text =
  String.split_on_char '\n' text
  |> List.filter (fun l -> not (String.equal (String.trim l) ""))

let read file =
  match In_channel.with_open_bin file In_channel.input_all with
  | text -> Some (String.trim text)
  | exception Sys_error _ -> None

let after_colon line =
  match String.index_opt line ':' with
  | Some i -> String.trim (String.sub line (i + 1) (String.length line - i - 1))
  | None -> ""

let chip () =
  if linux then
    Option.value ~default:"Linux"
      (Option.bind (read "/proc/cpuinfo") (fun info ->
           List.find_map
             (fun l ->
               if String.starts_with ~prefix:"model name" l then
                 Some (after_colon l)
               else None)
             (lines info)))
  else out [| "sysctl"; "-n"; "machdep.cpu.brand_string" |]

let cores () =
  Option.value ~default:0
    (int_of_string_opt
       (out (if linux then [| "nproc" |] else [| "sysctl"; "-n"; "hw.ncpu" |])))

let os () =
  if linux then "Linux " ^ out [| "uname"; "-r" |]
  else "macOS " ^ out [| "sw_vers"; "-productVersion" |]

(* On Linux, mains where a supply of that type is online, battery where only
   a battery is; a machine with no supply listed is on mains. *)
let power () =
  if linux then
    let dir = "/sys/class/power_supply" in
    let supplies =
      match Sys.readdir dir with
      | names -> Array.to_list names
      | exception Sys_error _ -> []
    in
    let of_type kind =
      List.filter
        (fun s ->
          Option.equal String.equal
            (read (Filename.concat (Filename.concat dir s) "type"))
            (Some kind))
        supplies
    in
    let online s =
      Option.equal String.equal
        (read (Filename.concat (Filename.concat dir s) "online"))
        (Some "1")
    in
    match (of_type "Mains", of_type "Battery") with
    | [], [] -> Mains
    | mains, _ when List.exists online mains -> Mains
    | _, _ :: _ -> Battery
    | _ :: _, [] -> Unknown
  else
    let batt = out [| "pmset"; "-g"; "batt" |] in
    let has = Text_search.contains batt in
    if has "'AC Power'" then Mains
    else if has "'Battery Power'" then Battery
    else Unknown

let low_power_mode () =
  if linux then None
  else
    List.find_map
      (fun l ->
        match
          String.split_on_char ' ' l
          |> List.filter (fun w -> not (String.equal w ""))
        with
        | [ "lowpowermode"; v ] -> Some (String.equal v "1")
        | _ -> None)
      (lines (out [| "pmset"; "-g" |]))

let others_busy () =
  let ours = Unix.getpid () in
  List.fold_left
    (fun sum l ->
      match
        String.split_on_char ' ' l
        |> List.filter (fun w -> not (String.equal w ""))
      with
      | pid :: cpu :: _ -> (
          match (int_of_string_opt pid, float_of_string_opt cpu) with
          | Some pid, Some cpu when pid <> ours -> sum +. cpu
          | _ -> sum)
      | _ -> sum)
    0.
    (lines (out [| "ps"; "-A"; "-o"; "pid=,pcpu=" |]))

let now () =
  {
    chip = chip ();
    cores = cores ();
    os = os ();
    power = power ();
    low_power_mode = low_power_mode ();
    others_busy = others_busy ();
  }

let commit () =
  match out [| "git"; "describe"; "--always"; "--dirty" |] with
  | "" -> "unknown"
  | c -> c

(* A package's version as the opam switch records it, where the build could
   not say: a package whose library records none. The switch keeps a
   directory for each package installed, named <package>.<version>. *)
let installed package =
  let prefix = package ^ "." in
  match Sys.getenv_opt "OPAM_SWITCH_PREFIX" with
  | None -> "unknown"
  | Some switch -> (
      match Sys.readdir (Filename.concat switch ".opam-switch/packages") with
      | exception Sys_error _ -> "unknown"
      | names -> (
          match
            List.find_opt
              (fun n -> String.starts_with ~prefix n)
              (Array.to_list names)
          with
          | Some n ->
              String.sub n (String.length prefix)
                (String.length n - String.length prefix)
          | None -> "unknown"))
