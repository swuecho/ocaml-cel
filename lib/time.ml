(* Timestamps and durations as CEL defines them (google.protobuf.Timestamp
   and google.protobuf.Duration): whole seconds plus nanoseconds. *)

type span = { seconds : int64; nanos : int }
type timestamp = span  (* nanos in [0, 1e9) *)
type duration = span  (* nanos in (-1e9, 1e9), same sign as seconds *)

let billion = 1_000_000_000
let min_timestamp_seconds = -62135596800L (* 0001-01-01T00:00:00Z *)
let max_timestamp_seconds = 253402300799L (* 9999-12-31T23:59:59Z *)
let max_duration_seconds = 315576000000L

let compare_span a b =
  let c = Int64.compare a.seconds b.seconds in
  if c <> 0 then c else Int.compare a.nanos b.nanos

let compare_timestamp = compare_span
let compare_duration = compare_span

(* Checked int64 arithmetic. *)
exception Overflow

let add64 a b =
  let s = Int64.add a b in
  if Int64.compare a 0L >= 0 = (Int64.compare b 0L >= 0) && Int64.compare s 0L >= 0 <> (Int64.compare a 0L >= 0)
  then raise Overflow
  else s

let normalize_duration seconds nanos =
  let seconds = add64 seconds (Int64.of_int (nanos / billion)) in
  let nanos = nanos mod billion in
  let seconds, nanos =
    if Int64.compare seconds 0L > 0 && nanos < 0 then (Int64.pred seconds, nanos + billion)
    else if Int64.compare seconds 0L < 0 && nanos > 0 then (Int64.succ seconds, nanos - billion)
    else (seconds, nanos)
  in
  { seconds; nanos }

let normalize_timestamp seconds nanos =
  let seconds = add64 seconds (Int64.of_int (nanos / billion)) in
  let nanos = nanos mod billion in
  if nanos < 0 then { seconds = Int64.pred seconds; nanos = nanos + billion }
  else { seconds; nanos }

let valid_duration d = Int64.compare (Int64.abs d.seconds) max_duration_seconds <= 0

let valid_timestamp t =
  Int64.compare t.seconds min_timestamp_seconds >= 0
  && Int64.compare t.seconds max_timestamp_seconds <= 0

let checked valid f = match f () with v when valid v -> Some v | _ -> None | exception Overflow -> None

let add_durations a b =
  checked valid_duration (fun () -> normalize_duration (add64 a.seconds b.seconds) (a.nanos + b.nanos))

let neg_duration d = { seconds = Int64.neg d.seconds; nanos = -d.nanos }
let sub_durations a b = add_durations a (neg_duration b)

let add_timestamp_duration t d =
  checked valid_timestamp (fun () ->
      normalize_timestamp (add64 t.seconds d.seconds) (t.nanos + d.nanos))

let sub_timestamps a b =
  checked valid_duration (fun () ->
      normalize_duration (add64 a.seconds (Int64.neg b.seconds)) (a.nanos - b.nanos))

(* Civil calendar (proleptic Gregorian), after Howard Hinnant's
   days_from_civil / civil_from_days. *)

let floor_div a b = if a >= 0 then a / b else ((a + 1) / b) - 1

let days_from_civil y m d =
  let y = if m <= 2 then y - 1 else y in
  let era = floor_div y 400 in
  let yoe = y - (era * 400) in
  let mp = (m + 9) mod 12 in
  let doy = ((153 * mp) + 2) / 5 + d - 1 in
  let doe = (yoe * 365) + (yoe / 4) - (yoe / 100) + doy in
  (era * 146097) + doe - 719468

let civil_from_days z =
  let z = z + 719468 in
  let era = floor_div z 146097 in
  let doe = z - (era * 146097) in
  let yoe = (doe - (doe / 1460) + (doe / 36524) - (doe / 146096)) / 365 in
  let y = yoe + (era * 400) in
  let doy = doe - ((365 * yoe) + (yoe / 4) - (yoe / 100)) in
  let mp = ((5 * doy) + 2) / 153 in
  let d = doy - (((153 * mp) + 2) / 5) + 1 in
  let m = if mp < 10 then mp + 3 else mp - 9 in
  ((if m <= 2 then y + 1 else y), m, d)

let is_leap y = (y mod 4 = 0 && y mod 100 <> 0) || y mod 400 = 0

let days_in_month y m =
  match m with
  | 2 -> if is_leap y then 29 else 28
  | 4 | 6 | 9 | 11 -> 30
  | _ -> 31

(* RFC 3339 *)

let digits s i n =
  if i + n > String.length s then None
  else
    let v = ref 0 in
    let ok = ref true in
    for k = i to i + n - 1 do
      match s.[k] with
      | '0' .. '9' as c -> v := (!v * 10) + Char.code c - 48
      | _ -> ok := false
    done;
    if !ok then Some !v else None

let parse_timestamp s =
  let ( let* ) = Option.bind in
  let expect i c = if i < String.length s && s.[i] = c then Some () else None in
  let* y = digits s 0 4 in
  let* () = expect 4 '-' in
  let* mo = digits s 5 2 in
  let* () = expect 7 '-' in
  let* d = digits s 8 2 in
  let* () = if 10 < String.length s && (s.[10] = 'T' || s.[10] = 't') then Some () else None in
  let* h = digits s 11 2 in
  let* () = expect 13 ':' in
  let* mi = digits s 14 2 in
  let* () = expect 16 ':' in
  let* sec = digits s 17 2 in
  let i = 19 in
  let i, nanos =
    if i < String.length s && s.[i] = '.' then (
      let j = ref (i + 1) in
      while !j < String.length s && s.[!j] >= '0' && s.[!j] <= '9' do
        incr j
      done;
      let frac = String.sub s (i + 1) (!j - i - 1) in
      let frac9 = if String.length frac > 9 then String.sub frac 0 9 else frac in
      let n = if frac9 = "" then -1 else int_of_string frac9 in
      (!j, if n < 0 then -1 else n * int_of_float (10. ** float_of_int (9 - String.length frac9))))
    else (i, 0)
  in
  let* () = if nanos < 0 then None else Some () in
  let* offset =
    if i < String.length s && (s.[i] = 'Z' || s.[i] = 'z') && i + 1 = String.length s then Some 0
    else if i + 6 = String.length s && (s.[i] = '+' || s.[i] = '-') && s.[i + 3] = ':' then
      let* oh = digits s (i + 1) 2 in
      let* om = digits s (i + 4) 2 in
      if oh > 23 || om > 59 then None
      else Some ((if s.[i] = '-' then -1 else 1) * ((oh * 3600) + (om * 60)))
    else None
  in
  if mo < 1 || mo > 12 || d < 1 || d > days_in_month y mo || h > 23 || mi > 59 || sec > 59 then
    None
  else
    let days = days_from_civil y mo d in
    let seconds =
      Int64.of_int ((days * 86400) + (h * 3600) + (mi * 60) + sec - offset)
    in
    let t = { seconds; nanos } in
    if valid_timestamp t then Some t else None

let fraction nanos =
  if nanos = 0 then ""
  else
    let s = Printf.sprintf "%09d" nanos in
    let n = ref 9 in
    while !n > 0 && s.[!n - 1] = '0' do
      decr n
    done;
    "." ^ String.sub s 0 !n

let split_seconds seconds =
  let s = Int64.to_int seconds in
  let days = floor_div s 86400 in
  (days, s - (days * 86400))

let timestamp_to_string t =
  let days, secs = split_seconds t.seconds in
  let y, m, d = civil_from_days days in
  Printf.sprintf "%04d-%02d-%02dT%02d:%02d:%02d%sZ" y m d (secs / 3600) (secs / 60 mod 60)
    (secs mod 60) (fraction t.nanos)

let duration_to_string d =
  let neg = Int64.compare d.seconds 0L < 0 || d.nanos < 0 in
  Printf.sprintf "%s%Lu%ss" (if neg then "-" else "") (Int64.abs d.seconds) (fraction (abs d.nanos))

(* Go-style durations: "1h30m", "-1.5s", "100ms", "2us", "3ns". *)
let parse_duration s =
  let n = String.length s in
  let neg, i = if n > 0 && (s.[0] = '-' || s.[0] = '+') then (s.[0] = '-', 1) else (false, 0) in
  let units =
    (* unit, (seconds, nanos) per unit *)
    [
      ("h", (3600L, 0)); ("ms", (0L, 1_000_000)); ("m", (60L, 0)); ("s", (1L, 0));
      ("us", (0L, 1000)); ("\xc2\xb5s", (0L, 1000)); ("\xce\xbcs", (0L, 1000)); ("ns", (0L, 1));
    ]
  in
  let starts_with i p = i + String.length p <= n && String.sub s i (String.length p) = p in
  let rec go i acc_s acc_n =
    if i >= n then Some (acc_s, acc_n)
    else
      let j = ref i in
      while !j < n && s.[!j] >= '0' && s.[!j] <= '9' do incr j done;
      let int_part = String.sub s i (!j - i) in
      let frac =
        if !j < n && s.[!j] = '.' then (
          let k = !j + 1 in
          j := k;
          while !j < n && s.[!j] >= '0' && s.[!j] <= '9' do incr j done;
          String.sub s k (!j - k))
        else ""
      in
      if int_part = "" && frac = "" then None
      else
        match List.find_opt (fun (u, _) -> starts_with !j u) units with
        | None -> None
        | Some (u, (us, un)) -> (
            match Int64.of_string_opt (if int_part = "" then "0" else int_part) with
            | None -> None
            | Some iv -> (
                try
                  (* whole part *)
                  let ws = Int64.mul iv us in
                  if Int64.compare us 0L > 0 && Int64.compare (Int64.div ws us) iv <> 0 then raise Overflow;
                  let wn = Int64.mul iv (Int64.of_int un) in
                  (* fractional part, truncated to 9 digits *)
                  let f9 = if String.length frac > 9 then String.sub frac 0 9 else frac in
                  let fnum = if f9 = "" then 0L else Int64.of_string f9 in
                  let pow = Int64.of_float (10. ** float_of_int (String.length f9)) in
                  let fs_total = Int64.mul fnum us in
                  let fs = Int64.div fs_total pow in
                  let rem = Int64.rem fs_total pow in
                  let fn =
                    Int64.add
                      (Int64.div (Int64.mul rem 1_000_000_000L) pow)
                      (Int64.div (Int64.mul fnum (Int64.of_int un)) pow)
                  in
                  let total_n = Int64.add wn fn in
                  let secs = add64 (add64 acc_s ws) (add64 fs (Int64.div total_n 1_000_000_000L)) in
                  let nanos = Int64.add acc_n (Int64.rem total_n 1_000_000_000L) in
                  go (!j + String.length u) secs nanos
                with Overflow -> None))
  in
  if i >= n then None
  else if String.sub s i (n - i) = "0" then Some { seconds = 0L; nanos = 0 }
  else
    match go i 0L 0L with
    | None -> None
    | Some (secs, nanos) -> (
        try
          let secs = add64 secs (Int64.div nanos 1_000_000_000L) in
          let nanos = Int64.to_int (Int64.rem nanos 1_000_000_000L) in
          let d = if neg then { seconds = Int64.neg secs; nanos = -nanos } else { seconds = secs; nanos } in
          if valid_duration d then Some d else None
        with Overflow -> None)

(* Time zones: "UTC", fixed offsets "+05:30" / "-08:00", or IANA names read
   from the system's zoneinfo files (TZif). *)

type zone = { transitions : int64 array; offsets : int array; initial : int }

let zoneinfo_dirs () =
  (match Sys.getenv_opt "ZONEINFO" with Some d -> [ d ] | None -> [])
  @ [ "/usr/share/zoneinfo"; "/usr/lib/zoneinfo"; "/usr/share/lib/zoneinfo"; "/etc/zoneinfo" ]

let be32 s i =
  let b k = Char.code s.[i + k] in
  let v = (b 0 lsl 24) lor (b 1 lsl 16) lor (b 2 lsl 8) lor b 3 in
  if v land 0x80000000 <> 0 then v - (1 lsl 32) else v

let be64 s i = Int64.logor (Int64.shift_left (Int64.of_int (be32 s i)) 32) (Int64.logand (Int64.of_int (be32 s (i + 4))) 0xFFFFFFFFL)

let parse_tzif s =
  if String.length s < 44 || String.sub s 0 4 <> "TZif" then None
  else
    let counts at = Array.init 6 (fun k -> be32 s (at + 20 + (4 * k))) in
    let block at time_size =
      let c = counts at in
      let isut, isstd, leap, timecnt, typecnt, charcnt = (c.(0), c.(1), c.(2), c.(3), c.(4), c.(5)) in
      let p = at + 44 in
      let times =
        Array.init timecnt (fun k ->
            if time_size = 4 then Int64.of_int (be32 s (p + (4 * k))) else be64 s (p + (8 * k)))
      in
      let p = p + (timecnt * time_size) in
      let idx = Array.init timecnt (fun k -> Char.code s.[p + k]) in
      let p = p + timecnt in
      let types = Array.init typecnt (fun k -> (be32 s (p + (6 * k)), Char.code s.[p + (6 * k) + 4])) in
      let size =
        44 + (timecnt * time_size) + timecnt + (typecnt * 6) + charcnt
        + (leap * (time_size + 4)) + isstd + isut
      in
      let offsets = Array.map (fun i -> fst types.(i)) idx in
      let initial =
        match Array.to_list types |> List.find_opt (fun (_, dst) -> dst = 0) with
        | Some (o, _) -> o
        | None -> if typecnt > 0 then fst types.(0) else 0
      in
      ({ transitions = times; offsets; initial }, size)
    in
    try
      let v1, size = block 0 4 in
      if s.[4] >= '2' then Some (fst (block size 8)) else Some v1
    with Invalid_argument _ -> None

module String_map = Map.Make (String)

let zone_cache : zone String_map.t Atomic.t = Atomic.make String_map.empty

let valid_zone_name name =
  name <> ""
  && String.for_all
       (fun c ->
         (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9')
         || c = '/' || c = '_' || c = '-' || c = '+')
       name
  && (not (String.length name >= 2 && String.sub name 0 2 = ".."))
  && name.[0] <> '/'
  && not (List.mem ".." (String.split_on_char '/' name))

let load_zone name =
  match String_map.find_opt name (Atomic.get zone_cache) with
  | Some z -> Some z
  | None ->
      if not (valid_zone_name name) then None
      else
        let rec try_dirs = function
          | [] -> None
          | d :: rest -> (
              let path = Filename.concat d name in
              match In_channel.with_open_bin path In_channel.input_all with
              | s -> ( match parse_tzif s with Some z -> Some z | None -> try_dirs rest)
              | exception Sys_error _ -> try_dirs rest)
        in
        let z = try_dirs (zoneinfo_dirs ()) in
        Option.iter
          (fun z ->
            let rec update () =
              let m = Atomic.get zone_cache in
              if not (Atomic.compare_and_set zone_cache m (String_map.add name z m)) then update ()
            in
            update ())
          z;
        z

let zone_offset z seconds =
  let n = Array.length z.transitions in
  if n = 0 || Int64.compare seconds z.transitions.(0) < 0 then z.initial
  else
    (* last transition <= seconds; later dates keep the last offset *)
    let lo = ref 0 and hi = ref (n - 1) in
    while !lo < !hi do
      let mid = (!lo + !hi + 1) / 2 in
      if Int64.compare z.transitions.(mid) seconds <= 0 then lo := mid else hi := mid - 1
    done;
    z.offsets.(!lo)

(* Offset from UTC, in seconds, of [tz] at the instant [seconds]. *)
let offset_of_zone tz seconds =
  let n = String.length tz in
  if tz = "UTC" || tz = "Z" then Ok 0
  else if n = 6 && (tz.[0] = '+' || tz.[0] = '-') && tz.[3] = ':' then
    match (digits tz 1 2, digits tz 4 2) with
    | Some h, Some m when h <= 23 && m <= 59 ->
        Ok ((if tz.[0] = '-' then -1 else 1) * ((h * 3600) + (m * 60)))
    | _ -> Error ("invalid time zone offset " ^ tz)
  else if n = 5 && tz.[2] = ':' then
    match (digits tz 0 2, digits tz 3 2) with
    | Some h, Some m when h <= 23 && m <= 59 -> Ok ((h * 3600) + (m * 60))
    | _ -> Error ("invalid time zone offset " ^ tz)
  else
    match load_zone tz with
    | Some z -> Ok (zone_offset z seconds)
    | None -> Error ("unknown time zone " ^ tz)

type civil = {
  year : int;
  month : int;  (** 1-12 *)
  day : int;  (** 1-31 *)
  hour : int;
  minute : int;
  second : int;
  millis : int;
  day_of_week : int;  (** 0 = Sunday *)
  day_of_year : int;  (** 0-based *)
}

let civil ?(tz = "UTC") (t : timestamp) =
  match offset_of_zone tz t.seconds with
  | Error e -> Error e
  | Ok off ->
      let days, secs = split_seconds (Int64.add t.seconds (Int64.of_int off)) in
      let year, month, day = civil_from_days days in
      Ok
        {
          year;
          month;
          day;
          hour = secs / 3600;
          minute = secs / 60 mod 60;
          second = secs mod 60;
          millis = t.nanos / 1_000_000;
          day_of_week = (((days mod 7) + 7 + 4) mod 7) (* 1970-01-01 was a Thursday *);
          day_of_year = days - days_from_civil year 1 1;
        }
