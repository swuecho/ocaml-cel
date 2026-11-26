(* CEL runtime values. See value.mli. *)

type key = Key_bool of bool | Key_int of int64 | Key_uint of int64 | Key_string of string

(* Int and uint keys holding the same number are the same key, so that
   {1: x}[1u] finds x, as CEL's heterogeneous equality requires. *)
let compare_key a b =
  let rank = function Key_bool _ -> 0 | Key_int _ | Key_uint _ -> 1 | Key_string _ -> 2 in
  match (a, b) with
  | Key_bool x, Key_bool y -> Bool.compare x y
  | Key_int x, Key_int y -> Int64.compare x y
  | Key_uint x, Key_uint y -> Int64.unsigned_compare x y
  | Key_int x, Key_uint y -> if Int64.compare x 0L < 0 then -1 else Int64.unsigned_compare x y
  | Key_uint x, Key_int y -> if Int64.compare y 0L < 0 then 1 else Int64.unsigned_compare x y
  | Key_string x, Key_string y -> String.compare x y
  | _ -> Int.compare (rank a) (rank b)

module Key_map = Map.Make (struct
  type t = key

  let compare = compare_key
end)

type t =
  | Null
  | Bool of bool
  | Int of int64
  | Uint of int64
  | Double of float
  | String of string
  | Bytes of string
  | List of t array
  | Map of map
  | Timestamp of Time.timestamp
  | Duration of Time.duration
  | Type of string
  | Message of message

and map = { index : t Key_map.t; order : key list }
and message = { desc : Descriptor.message; fields : t Descriptor.Int_map.t }

let value_of_key = function
  | Key_bool b -> Bool b
  | Key_int i -> Int i
  | Key_uint u -> Uint u
  | Key_string s -> String s

let two_63 = 9223372036854775808.0
let two_64 = 18446744073709551616.0

(* The key a value is stored under, if it can be a map key. *)
let key_of_value = function
  | Bool b -> Some (Key_bool b)
  | Int i -> Some (Key_int i)
  | Uint u -> Some (Key_uint u)
  | String s -> Some (Key_string s)
  | _ -> None

(* For lookups, a double with an integral value also finds an int/uint key. *)
let lookup_key = function
  | Double d when Float.is_integer d && d >= -.two_63 && d < two_64 ->
      if d < two_63 then Some (Key_int (Int64.of_float d))
      else Some (Key_uint (Int64.add (Int64.of_float (d -. two_63)) Int64.min_int))
  | v -> key_of_value v

let empty_map = { index = Key_map.empty; order = [] }
let map_size m = Key_map.cardinal m.index

let map_find m k = match lookup_key k with Some k -> Key_map.find_opt k m.index | None -> None

let map_bindings m =
  List.map (fun k -> (value_of_key k, Key_map.find k m.index)) m.order

(* Build a map; [Error k] reports the first duplicate key [k], [Error] with
   an unsupported key type is reported by the caller via [key_of_value]. *)
let map_of_list entries =
  let rec go index order = function
    | [] -> Ok { index; order = List.rev order }
    | (k, v) :: rest -> (
        match key_of_value k with
        | None -> Error (`Bad_key k)
        | Some key ->
            if Key_map.mem key index then Error (`Duplicate k)
            else go (Key_map.add key v index) (key :: order) rest)
  in
  go Key_map.empty [] entries

let type_name = function
  | Null -> "null_type"
  | Bool _ -> "bool"
  | Int _ -> "int"
  | Uint _ -> "uint"
  | Double _ -> "double"
  | String _ -> "string"
  | Bytes _ -> "bytes"
  | List _ -> "list"
  | Map _ -> "map"
  | Timestamp _ -> "google.protobuf.Timestamp"
  | Duration _ -> "google.protobuf.Duration"
  | Type _ -> "type"
  | Message m -> m.desc.full_name

(* Numbers on one number line. An int or uint compared with a double is
   converted to double first, as the cel-spec conformance tests require
   (so 9223372036854775807 is not < 9223372036854775808.0). [None] when a
   NaN is involved. *)

let uint_to_float u =
  if Int64.compare u 0L >= 0 then Int64.to_float u
  else
    (* round-to-odd halving keeps the final rounding correct *)
    let half = Int64.logor (Int64.shift_right_logical u 1) (Int64.logand u 1L) in
    Int64.to_float half *. 2.0

let compare_floats x y =
  if Float.is_nan x || Float.is_nan y then None
  else Some (if x < y then -1 else if x > y then 1 else 0)

let compare_int_double i d = compare_floats (Int64.to_float i) d
let compare_uint_double u d = compare_floats (uint_to_float u) d

let compare_numbers a b =
  let flip = Option.map (fun c -> -c) in
  match (a, b) with
  | Int x, Int y -> Some (Int64.compare x y)
  | Uint x, Uint y -> Some (Int64.unsigned_compare x y)
  | Double x, Double y -> compare_floats x y
  | Int x, Uint y -> Some (compare_key (Key_int x) (Key_uint y))
  | Uint x, Int y -> Some (compare_key (Key_uint x) (Key_int y))
  | Int x, Double y -> compare_int_double x y
  | Double x, Int y -> flip (compare_int_double y x)
  | Uint x, Double y -> compare_uint_double x y
  | Double x, Uint y -> flip (compare_uint_double y x)
  | _ -> invalid_arg "compare_numbers"

let is_number = function Int _ | Uint _ | Double _ -> true | _ -> false

let rec equal a b =
  match (a, b) with
  | _ when is_number a && is_number b -> compare_numbers a b = Some 0
  | Null, Null -> true
  | Bool x, Bool y -> x = y
  | String x, String y | Bytes x, Bytes y | Type x, Type y -> String.equal x y
  | List xs, List ys ->
      Array.length xs = Array.length ys
      &&
      let rec go i = i >= Array.length xs || (equal xs.(i) ys.(i) && go (i + 1)) in
      go 0
  | Map x, Map y ->
      map_size x = map_size y
      && Key_map.for_all
           (fun k v ->
             match Key_map.find_opt k y.index with Some w -> equal v w | None -> false)
           x.index
  | Timestamp x, Timestamp y -> Time.compare_timestamp x y = 0
  | Duration x, Duration y -> Time.compare_duration x y = 0
  | Message x, Message y ->
      String.equal x.desc.full_name y.desc.full_name
      && Descriptor.Int_map.equal equal x.fields y.fields
  | _ -> false

(* Ordering for <, <=, >, >=. [Error ()] means no such overload; [Ok None]
   means unordered (NaN). *)
let compare a b =
  match (a, b) with
  | _ when is_number a && is_number b -> Ok (compare_numbers a b)
  | Bool x, Bool y -> Ok (Some (Bool.compare x y))
  | String x, String y | Bytes x, Bytes y -> Ok (Some (String.compare x y))
  | Timestamp x, Timestamp y -> Ok (Some (Time.compare_timestamp x y))
  | Duration x, Duration y -> Ok (Some (Time.compare_duration x y))
  | _ -> Error ()

(* Go's strconv.FormatFloat(f, 'g', -1, 64), which CEL implementations use
   for string(double): shortest round-tripping digits, exponent form when
   the exponent is < -4 or >= 21. *)
let format_double f =
  if Float.is_nan f then "NaN"
  else if f = Float.infinity then "+Inf"
  else if f = Float.neg_infinity then "-Inf"
  else if f = 0.0 then if Float.sign_bit f then "-0" else "0"
  else
    let rec shortest p =
      let s = Printf.sprintf "%.*e" p f in
      if p >= 16 || float_of_string s = f then s else shortest (p + 1)
    in
    let s = shortest 0 in
    let neg = s.[0] = '-' in
    let s = if neg then String.sub s 1 (String.length s - 1) else s in
    let epos = String.index s 'e' in
    let mantissa = String.sub s 0 epos in
    let exp = int_of_string (String.sub s (epos + 1) (String.length s - epos - 1)) in
    let digits = String.concat "" (String.split_on_char '.' mantissa) in
    let nd = String.length digits in
    let body =
      if exp < -4 || exp >= 21 then
        let m =
          if nd = 1 then digits else String.sub digits 0 1 ^ "." ^ String.sub digits 1 (nd - 1)
        in
        Printf.sprintf "%se%c%02d" m (if exp < 0 then '-' else '+') (abs exp)
      else if exp < 0 then "0." ^ String.make (-exp - 1) '0' ^ digits
      else if exp + 1 >= nd then digits ^ String.make (exp + 1 - nd) '0'
      else String.sub digits 0 (exp + 1) ^ "." ^ String.sub digits (exp + 1) (nd - exp - 1)
    in
    if neg then "-" ^ body else body

let quote ~bytes s =
  let b = Buffer.create (String.length s + 2) in
  if bytes then Buffer.add_char b 'b';
  Buffer.add_char b '"';
  String.iter
    (fun c ->
      match c with
      | '"' -> Buffer.add_string b "\\\""
      | '\\' -> Buffer.add_string b "\\\\"
      | '\n' -> Buffer.add_string b "\\n"
      | '\r' -> Buffer.add_string b "\\r"
      | '\t' -> Buffer.add_string b "\\t"
      | c when Char.code c < 0x20 || Char.code c = 0x7f || (bytes && Char.code c >= 0x80) ->
          Printf.bprintf b "\\x%02x" (Char.code c)
      | c -> Buffer.add_char b c)
    s;
  Buffer.add_char b '"';
  Buffer.contents b

let rec to_string = function
  | Null -> "null"
  | Bool b -> string_of_bool b
  | Int i -> Int64.to_string i
  | Uint u -> Printf.sprintf "%Luu" u
  | Double f ->
      let s = format_double f in
      if String.exists (fun c -> c = '.' || c = 'e' || c = 'N' || c = 'I') s then s else s ^ ".0"
  | String s -> quote ~bytes:false s
  | Bytes s -> quote ~bytes:true s
  | List xs -> "[" ^ String.concat ", " (Array.to_list (Array.map to_string xs)) ^ "]"
  | Map m ->
      "{"
      ^ String.concat ", "
          (List.map (fun (k, v) -> to_string k ^ ": " ^ to_string v) (map_bindings m))
      ^ "}"
  | Timestamp t -> Printf.sprintf "timestamp(%S)" (Time.timestamp_to_string t)
  | Duration d -> Printf.sprintf "duration(%S)" (Time.duration_to_string d)
  | Type name -> name
  | Message m ->
      m.desc.full_name ^ "{"
      ^ String.concat ", "
          (List.map
             (fun (n, v) ->
               let name =
                 match Descriptor.find_field_number m.desc n with Some f -> f.name | None -> string_of_int n
               in
               name ^ ": " ^ to_string v)
             (Descriptor.Int_map.bindings m.fields))
      ^ "}"

let pp ppf v = Format.pp_print_string ppf (to_string v)

type json =
  [ `Null
  | `Bool of bool
  | `Int of int
  | `Float of float
  | `String of string
  | `List of json list
  | `Assoc of (string * json) list ]

let rec of_json (j : json) =
  match j with
  | `Null -> Null
  | `Bool b -> Bool b
  | `Int i -> Int (Int64.of_int i)
  | `Float f -> Double f
  | `String s -> String s
  | `List xs -> List (Array.of_list (List.map of_json xs))
  | `Assoc kvs ->
      (* Later duplicates win, as in most JSON readers. *)
      let index, order =
        List.fold_left
          (fun (index, order) (k, v) ->
            let key = Key_string k in
            let order = if Key_map.mem key index then order else key :: order in
            (Key_map.add key (of_json v) index, order))
          (Key_map.empty, []) kvs
      in
      Map { index; order = List.rev order }

let list xs = List (Array.of_list xs)

let map_exn entries =
  match map_of_list entries with
  | Ok m -> Map m
  | Error (`Bad_key k) -> invalid_arg ("Cel.Value.map: unsupported key " ^ to_string k)
  | Error (`Duplicate k) -> invalid_arg ("Cel.Value.map: duplicate key " ^ to_string k)

let map entries = map_exn entries
