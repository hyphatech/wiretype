module Date = struct
  type t = { year : int; month : int; day : int }

  let leap year = year mod 4 = 0 && (year mod 100 <> 0 || year mod 400 = 0)

  let days_in year = function
    | 2 -> if leap year then 29 else 28
    | 4 | 6 | 9 | 11 -> 30
    | _ -> 31

  let v ~year ~month ~day =
    if
      year >= 0 && year <= 9999 && month >= 1 && month <= 12 && day >= 1
      && day <= days_in year month
    then Some { year; month; day }
    else None

  let equal a b =
    Int.equal a.year b.year && Int.equal a.month b.month
    && Int.equal a.day b.day

  let write b { year; month; day } =
    Buffer.add_string b (Printf.sprintf "%04d-%02d-%02d" year month day)
end

module Time = struct
  type t = { hour : int; minute : int; second : int; nanosecond : int }

  let v ~hour ~minute ~second ~nanosecond =
    if
      hour >= 0 && hour <= 23 && minute >= 0 && minute <= 59 && second >= 0
      && second <= 60 && nanosecond >= 0 && nanosecond <= 999_999_999
    then Some { hour; minute; second; nanosecond }
    else None

  let equal a b =
    Int.equal a.hour b.hour
    && Int.equal a.minute b.minute
    && Int.equal a.second b.second
    && Int.equal a.nanosecond b.nanosecond

  (* The fraction in as few digits as hold it, and none when it is 0. *)
  let write b { hour; minute; second; nanosecond } =
    Buffer.add_string b (Printf.sprintf "%02d:%02d:%02d" hour minute second);
    if nanosecond > 0 then (
      let digits = Printf.sprintf "%09d" nanosecond in
      let len = ref 9 in
      while Char.equal digits.[!len - 1] '0' do
        decr len
      done;
      Buffer.add_char b '.';
      Buffer.add_string b (String.sub digits 0 !len))
end

module Date_time = struct
  type t = { date : Date.t; time : Time.t; offset_minutes : int option }

  let most = (23 * 60) + 59

  let v ~date ~time ~offset_minutes =
    match offset_minutes with
    | Some minutes when minutes < -most || minutes > most -> None
    | Some _ | None -> Some { date; time; offset_minutes }

  let equal a b =
    Date.equal a.date b.date && Time.equal a.time b.time
    && Option.equal Int.equal a.offset_minutes b.offset_minutes

  let write b { date; time; offset_minutes } =
    Date.write b date;
    Buffer.add_char b 'T';
    Time.write b time;
    match offset_minutes with
    | None -> ()
    | Some 0 -> Buffer.add_char b 'Z'
    | Some minutes ->
        Buffer.add_string b
          (Printf.sprintf "%c%02d:%02d"
             (if minutes < 0 then '-' else '+')
             (abs minutes / 60)
             (abs minutes mod 60))
end

type t =
  | Null
  | Bool of bool
  | Int of int64
  | Number of float
  | String of string
  | Date_time of Date_time.t
  | Date of Date.t
  | Time of Time.t
  | Array of t list
  | Object of (string * t) list

(* A double is that integer where it is whole, within 64 bits, and converts
   back to it: [Int64.of_float] is defined only there. *)
let equal_whole n f =
  Float.is_integer f
  && Float.compare f (-0x1p63) >= 0
  && Float.compare f 0x1p63 < 0
  && Int64.equal (Int64.of_float f) n

let rec equal a b =
  match (a, b) with
  | Null, Null -> true
  | Bool x, Bool y -> Bool.equal x y
  | Number x, Number y -> Float.equal x y
  | Int x, Int y -> Int64.equal x y
  | Int n, Number f | Number f, Int n -> equal_whole n f
  | String x, String y -> String.equal x y
  | Date_time x, Date_time y -> Date_time.equal x y
  | Date x, Date y -> Date.equal x y
  | Time x, Time y -> Time.equal x y
  | Array xs, Array ys -> List.equal equal xs ys
  | Object xs, Object ys ->
      List.equal (fun (n, x) (m, y) -> String.equal n m && equal x y) xs ys
  | ( ( Null | Bool _ | Int _ | Number _ | String _ | Date_time _ | Date _
      | Time _ | Array _ | Object _ ),
      _ ) ->
      false

let find name = function
  | Object members -> List.assoc_opt name members
  | Null | Bool _ | Int _ | Number _ | String _ | Date_time _ | Date _ | Time _
  | Array _ ->
      None

(* An RFC 3339 text needs no escape. *)
let quoted b write =
  Buffer.add_char b '"';
  write b;
  Buffer.add_char b '"'

let rec write b = function
  | Null -> Buffer.add_string b "null"
  | Bool x -> Buffer.add_string b (if x then "true" else "false")
  | Int n -> Writing.int64 b n
  | Number f -> Text.number b f
  | String s -> Text.string b s
  | Date_time x -> quoted b (fun b -> Date_time.write b x)
  | Date x -> quoted b (fun b -> Date.write b x)
  | Time x -> quoted b (fun b -> Time.write b x)
  | Array items ->
      Buffer.add_char b '[';
      List.iteri
        (fun i v ->
          if i > 0 then Buffer.add_char b ',';
          write b v)
        items;
      Buffer.add_char b ']'
  | Object members ->
      Buffer.add_char b '{';
      List.iteri
        (fun i (name, v) ->
          if i > 0 then Buffer.add_char b ',';
          Text.string b name;
          Buffer.add_char b ':';
          write b v)
        members;
      Buffer.add_char b '}'

let to_string v =
  let b = Buffer.create 256 in
  write b v;
  Buffer.contents b

let pp ppf v = Format.pp_print_string ppf (to_string v)
