(* A tree-walking evaluator for CEL, following the "Evaluation" and
   "Standard Definitions" sections of cel-spec's doc/langdef.md. *)

open Ast
module V = Value

type error = { message : string; loc : Position.loc }
type func = Value.t list -> (Value.t, string) result

module String_map = Map.Make (String)

type env = {
  lookup : string -> Value.t option;
  functions : func String_map.t;
  container : string list;  (** e.g. ["a"; "b"] for container "a.b" *)
  locals : (string * Value.t) list;  (** comprehension variables *)
  types : Types.t;
}

let ( let* ) = Result.bind
let fail loc message = Error { message; loc }
let failf loc fmt = Printf.ksprintf (fail loc) fmt
let with_loc loc = function Ok v -> Ok v | Error message -> fail loc message

let signature args = "(" ^ String.concat ", " (List.map V.type_name args) ^ ")"

let no_overload name args =
  Error (Printf.sprintf "no matching overload for '%s' applied to %s" name (signature args))

(* Types that can be named in expressions, e.g. [type(x) == int]. *)
let type_names =
  [
    "bool"; "int"; "uint"; "double"; "string"; "bytes"; "list"; "map"; "null_type"; "type";
    "google.protobuf.Timestamp"; "google.protobuf.Duration";
  ]

(* Integer arithmetic with overflow errors. *)

let overflow = Error "integer overflow"

let int_add a b =
  let s = Int64.add a b in
  if Int64.compare a 0L >= 0 = (Int64.compare b 0L >= 0)
     && Int64.compare s 0L >= 0 <> (Int64.compare a 0L >= 0)
  then overflow
  else Ok (V.Int s)

let int_sub a b =
  let s = Int64.sub a b in
  if Int64.compare a 0L >= 0 <> (Int64.compare b 0L >= 0)
     && Int64.compare s 0L >= 0 <> (Int64.compare a 0L >= 0)
  then overflow
  else Ok (V.Int s)

let int_mul a b =
  let p = Int64.mul a b in
  if
    (a = -1L && b = Int64.min_int)
    || (b = -1L && a = Int64.min_int)
    || (a <> 0L && Int64.div p a <> b)
  then overflow
  else Ok (V.Int p)

let int_div a b =
  if b = 0L then Error "divide by zero"
  else if a = Int64.min_int && b = -1L then overflow
  else Ok (V.Int (Int64.div a b))

let int_rem a b =
  if b = 0L then Error "modulus by zero"
  else if a = Int64.min_int && b = -1L then overflow
  else Ok (V.Int (Int64.rem a b))

let uint_add a b =
  let s = Int64.add a b in
  if Int64.unsigned_compare s a < 0 then overflow else Ok (V.Uint s)

let uint_sub a b = if Int64.unsigned_compare a b < 0 then overflow else Ok (V.Uint (Int64.sub a b))

let uint_mul a b =
  let p = Int64.mul a b in
  if a <> 0L && Int64.unsigned_div p a <> b then overflow else Ok (V.Uint p)

let uint_div a b = if b = 0L then Error "divide by zero" else Ok (V.Uint (Int64.unsigned_div a b))
let uint_rem a b = if b = 0L then Error "modulus by zero" else Ok (V.Uint (Int64.unsigned_rem a b))

let binary_arith op a b =
  let name = "_" ^ binary_op_symbol op ^ "_" in
  match (op, a, b) with
  | Add, V.Int x, V.Int y -> int_add x y
  | Sub, V.Int x, V.Int y -> int_sub x y
  | Mul, V.Int x, V.Int y -> int_mul x y
  | Div, V.Int x, V.Int y -> int_div x y
  | Mod, V.Int x, V.Int y -> int_rem x y
  | Add, V.Uint x, V.Uint y -> uint_add x y
  | Sub, V.Uint x, V.Uint y -> uint_sub x y
  | Mul, V.Uint x, V.Uint y -> uint_mul x y
  | Div, V.Uint x, V.Uint y -> uint_div x y
  | Mod, V.Uint x, V.Uint y -> uint_rem x y
  | Add, V.Double x, V.Double y -> Ok (V.Double (x +. y))
  | Sub, V.Double x, V.Double y -> Ok (V.Double (x -. y))
  | Mul, V.Double x, V.Double y -> Ok (V.Double (x *. y))
  | Div, V.Double x, V.Double y -> Ok (V.Double (x /. y))
  | Add, V.String x, V.String y -> Ok (V.String (x ^ y))
  | Add, V.Bytes x, V.Bytes y -> Ok (V.Bytes (x ^ y))
  | Add, V.List x, V.List y -> Ok (V.List (Array.append x y))
  | Add, V.Timestamp t, V.Duration d | Add, V.Duration d, V.Timestamp t ->
      Option.to_result ~none:"timestamp overflow"
        (Option.map (fun t -> V.Timestamp t) (Time.add_timestamp_duration t d))
  | Add, V.Duration x, V.Duration y ->
      Option.to_result ~none:"duration overflow"
        (Option.map (fun d -> V.Duration d) (Time.add_durations x y))
  | Sub, V.Duration x, V.Duration y ->
      Option.to_result ~none:"duration overflow"
        (Option.map (fun d -> V.Duration d) (Time.sub_durations x y))
  | Sub, V.Timestamp t, V.Duration d ->
      Option.to_result ~none:"timestamp overflow"
        (Option.map (fun t -> V.Timestamp t) (Time.add_timestamp_duration t (Time.neg_duration d)))
  | Sub, V.Timestamp x, V.Timestamp y ->
      Option.to_result ~none:"duration overflow"
        (Option.map (fun d -> V.Duration d) (Time.sub_timestamps x y))
  | _ -> no_overload name [ a; b ]

let relation op a b =
  let name = "_" ^ binary_op_symbol op ^ "_" in
  match op with
  | Eq -> Ok (V.Bool (V.equal a b))
  | Ne -> Ok (V.Bool (not (V.equal a b)))
  | In -> (
      match b with
      | V.List xs -> Ok (V.Bool (Array.exists (V.equal a) xs))
      | V.Map m -> Ok (V.Bool (V.map_find m a <> None))
      | _ -> no_overload name [ a; b ])
  | _ -> (
      match V.compare a b with
      | Error () -> no_overload name [ a; b ]
      | Ok None -> Ok (V.Bool false)
      | Ok (Some c) ->
          Ok
            (V.Bool
               (match op with
               | Lt -> c < 0
               | Le -> c <= 0
               | Gt -> c > 0
               | Ge -> c >= 0
               | _ -> assert false)))

(* Conversions *)

let two_63 = 9223372036854775808.0
let two_64 = 18446744073709551616.0

let is_decimal s =
  let n = String.length s in
  let start = if n > 0 && (s.[0] = '-' || s.[0] = '+') then 1 else 0 in
  n > start && String.for_all (fun c -> c >= '0' && c <= '9') (String.sub s start (n - start))

let to_int = function
  | V.Int i -> Ok (V.Int i)
  | V.Uint u -> if Int64.compare u 0L < 0 then Error "range error: uint too large for int" else Ok (V.Int u)
  | V.Double d ->
      if Float.is_nan d || d <= -.two_63 || d >= two_63 then
        Error "range error: double out of int range"
      else Ok (V.Int (Int64.of_float d))
  | V.String s when is_decimal s -> (
      match Int64.of_string_opt s with
      | Some i -> Ok (V.Int i)
      | None -> Error ("range error: cannot convert '" ^ s ^ "' to int"))
  | V.String s -> Error ("cannot convert '" ^ s ^ "' to int")
  | V.Timestamp t -> Ok (V.Int t.seconds)
  | v -> no_overload "int" [ v ]

let to_uint = function
  | V.Uint u -> Ok (V.Uint u)
  | V.Int i -> if Int64.compare i 0L < 0 then Error "range error: negative int to uint" else Ok (V.Uint i)
  | V.Double d ->
      if Float.is_nan d || d < 0.0 || d >= two_64 then Error "range error: double out of uint range"
      else if d < two_63 then Ok (V.Uint (Int64.of_float d))
      else Ok (V.Uint (Int64.add (Int64.of_float (d -. two_63)) Int64.min_int))
  | V.String s when is_decimal s && s.[0] <> '-' && s.[0] <> '+' -> (
      match Int64.of_string_opt ("0u" ^ s) with
      | Some u -> Ok (V.Uint u)
      | None -> Error ("range error: cannot convert '" ^ s ^ "' to uint"))
  | V.String s -> Error ("cannot convert '" ^ s ^ "' to uint")
  | v -> no_overload "uint" [ v ]

let to_double = function
  | V.Double d -> Ok (V.Double d)
  | V.Int i -> Ok (V.Double (Int64.to_float i))
  | V.Uint u -> Ok (V.Double (V.uint_to_float u))
  | V.String s -> (
      let special =
        match String.lowercase_ascii s with
        | "nan" -> Some Float.nan
        | "inf" | "+inf" | "infinity" | "+infinity" -> Some Float.infinity
        | "-inf" | "-infinity" -> Some Float.neg_infinity
        | _ -> None
      in
      match special with
      | Some f -> Ok (V.Double f)
      | None ->
          let ok =
            s <> ""
            && String.for_all
                 (fun c -> (c >= '0' && c <= '9') || c = '.' || c = 'e' || c = 'E' || c = '+' || c = '-')
                 s
          in
          match if ok then float_of_string_opt s else None with
          | Some f -> Ok (V.Double f)
          | None -> Error ("cannot convert '" ^ s ^ "' to double"))
  | v -> no_overload "double" [ v ]

let to_string = function
  | V.String s -> Ok (V.String s)
  | V.Bool b -> Ok (V.String (string_of_bool b))
  | V.Int i -> Ok (V.String (Int64.to_string i))
  | V.Uint u -> Ok (V.String (Printf.sprintf "%Lu" u))
  | V.Double d -> Ok (V.String (V.format_double d))
  | V.Bytes b ->
      if String.is_valid_utf_8 b then Ok (V.String b) else Error "invalid UTF-8 in bytes"
  | V.Timestamp t -> Ok (V.String (Time.timestamp_to_string t))
  | V.Duration d -> Ok (V.String (Time.duration_to_string d))
  | v -> no_overload "string" [ v ]

let to_bool = function
  | V.Bool b -> Ok (V.Bool b)
  | V.String s -> (
      match s with
      | "1" | "t" | "T" | "true" | "TRUE" | "True" -> Ok (V.Bool true)
      | "0" | "f" | "F" | "false" | "FALSE" | "False" -> Ok (V.Bool false)
      | _ -> Error ("cannot convert '" ^ s ^ "' to bool"))
  | v -> no_overload "bool" [ v ]

let utf8_length s =
  let n = ref 0 in
  String.iter (fun c -> if Char.code c land 0xC0 <> 0x80 then incr n) s;
  !n

let size = function
  | V.String s -> Ok (V.Int (Int64.of_int (utf8_length s)))
  | V.Bytes b -> Ok (V.Int (Int64.of_int (String.length b)))
  | V.List xs -> Ok (V.Int (Int64.of_int (Array.length xs)))
  | V.Map m -> Ok (V.Int (Int64.of_int (V.map_size m)))
  | v -> no_overload "size" [ v ]

let regex_cache : (string * Re.re) list Atomic.t = Atomic.make []

let compile_regex pattern =
  match List.assoc_opt pattern (Atomic.get regex_cache) with
  | Some re -> Ok re
  | None -> (
      match Re.Perl.compile_pat pattern with
      | re ->
          let rec add () =
            let l = Atomic.get regex_cache in
            let l' = (pattern, re) :: (if List.length l >= 64 then [] else l) in
            if not (Atomic.compare_and_set regex_cache l l') then add ()
          in
          add ();
          Ok re
      | exception _ -> Error ("invalid regular expression: " ^ pattern))

let matches s pattern =
  let* re = compile_regex pattern in
  Ok (V.Bool (Re.execp re s))

let starts_with s p = String.length p <= String.length s && String.sub s 0 (String.length p) = p

let ends_with s p =
  let n = String.length s and m = String.length p in
  m <= n && String.sub s (n - m) m = p

let contains s p =
  let n = String.length s and m = String.length p in
  let rec go i = i + m <= n && (String.sub s i m = p || go (i + 1)) in
  go 0

let int i = Ok (V.Int (Int64.of_int i))

let time_getter name t tz =
  let* c = Time.civil ?tz t in
  match name with
  | "getFullYear" -> int c.year
  | "getMonth" -> int (c.month - 1)
  | "getDate" -> int c.day
  | "getDayOfMonth" -> int (c.day - 1)
  | "getDayOfWeek" -> int c.day_of_week
  | "getDayOfYear" -> int c.day_of_year
  | "getHours" -> int c.hour
  | "getMinutes" -> int c.minute
  | "getSeconds" -> int c.second
  | "getMilliseconds" -> int c.millis
  | _ -> assert false

let timestamp_getters =
  [
    "getFullYear"; "getMonth"; "getDate"; "getDayOfMonth"; "getDayOfWeek"; "getDayOfYear";
    "getHours"; "getMinutes"; "getSeconds"; "getMilliseconds";
  ]

(* The standard functions. [receiver] tells whether the call was written
   [x.f(args)] (then [args] starts with [x]) or [f(args)]. *)
let builtin ~receiver name args =
  match (receiver, name, args) with
  | _, "size", [ v ] -> size v
  | _, "matches", [ V.String s; V.String p ] -> matches s p
  | true, "contains", [ V.String s; V.String p ] -> Ok (V.Bool (contains s p))
  | true, "startsWith", [ V.String s; V.String p ] -> Ok (V.Bool (starts_with s p))
  | true, "endsWith", [ V.String s; V.String p ] -> Ok (V.Bool (ends_with s p))
  | false, "int", [ v ] -> to_int v
  | false, "uint", [ v ] -> to_uint v
  | false, "double", [ v ] -> to_double v
  | false, "string", [ v ] -> to_string v
  | false, "bool", [ v ] -> to_bool v
  | false, "bytes", [ V.Bytes b ] -> Ok (V.Bytes b)
  | false, "bytes", [ V.String s ] -> Ok (V.Bytes s)
  | false, "type", [ v ] -> Ok (V.Type (V.type_name v))
  | false, "dyn", [ v ] -> Ok v
  | false, "timestamp", [ V.Timestamp t ] -> Ok (V.Timestamp t)
  | false, "timestamp", [ V.String s ] -> (
      match Time.parse_timestamp s with
      | Some t -> Ok (V.Timestamp t)
      | None -> Error ("invalid timestamp '" ^ s ^ "'"))
  | false, "timestamp", [ V.Int i ] ->
      let t = { Time.seconds = i; nanos = 0 } in
      if Time.valid_timestamp t then Ok (V.Timestamp t) else Error "timestamp out of range"
  | false, "duration", [ V.Duration d ] -> Ok (V.Duration d)
  | false, "duration", [ V.String s ] -> (
      match Time.parse_duration s with
      | Some d -> Ok (V.Duration d)
      | None -> Error ("invalid duration '" ^ s ^ "'"))
  | true, _, [ V.Timestamp t ] when List.mem name timestamp_getters -> time_getter name t None
  | true, _, [ V.Timestamp t; V.String tz ] when List.mem name timestamp_getters ->
      time_getter name t (Some tz)
  | true, "getHours", [ V.Duration d ] -> Ok (V.Int (Int64.div d.seconds 3600L))
  | true, "getMinutes", [ V.Duration d ] -> Ok (V.Int (Int64.div d.seconds 60L))
  | true, "getSeconds", [ V.Duration d ] -> Ok (V.Int d.seconds)
  | true, "getMilliseconds", [ V.Duration d ] -> int (d.nanos / 1_000_000)
  | _ -> no_overload name args

let is_builtin_name name =
  List.mem name
    ([
       "size"; "matches"; "contains"; "startsWith"; "endsWith"; "int"; "uint"; "double";
       "string"; "bool"; "bytes"; "type"; "dyn"; "timestamp"; "duration";
     ]
    @ timestamp_getters)

(* Name resolution *)

(* [a.b.c] as (absolute, ["a"; "b"; "c"]) when the expression is a plain
   dotted name. *)
let rec dotted e =
  match e.desc with
  | Ident { absolute; name } -> Some (absolute, [ name ])
  | Select { operand; field; _ } -> (
      match dotted operand with Some (abs, names) -> Some (abs, names @ [ field ]) | None -> None)
  | _ -> None

(* Candidate qualified names for [name] in the container, most specific
   first: in container "a.b", name "x" is tried as "a.b.x", "a.x", "x". *)
let candidates env ~absolute name =
  if absolute then [ name ]
  else
    let rec prefixes = function
      | [] -> [ name ]
      | parts -> (String.concat "." parts ^ "." ^ name) :: prefixes (List.rev (List.tl (List.rev parts)))
    in
    prefixes env.container

let resolve_name env ~absolute name =
  let rec go = function
    | [] -> None
    | c :: rest -> (
        match env.lookup c with
        | Some v -> Some v
        | None -> (
            if List.mem c type_names || Message.is_type_name env.types c then Some (V.Type c)
            else
              match Message.enum_constant env.types c with
              | Some v -> Some v
              | None -> go rest))
  in
  go (candidates env ~absolute name)

let select env loc v field =
  match v with
  | V.Map m -> (
      match V.map_find m (V.String field) with
      | Some x -> Ok x
      | None -> failf loc "no such key: '%s'" field)
  | V.Message m -> with_loc loc (Message.get env.types m field)
  | v -> failf loc "type '%s' does not support field selection" (V.type_name v)

let rec eval env e =
  match e.desc with
  | Const c -> Ok (const c)
  | Ident { absolute; name } -> (
      match (absolute, List.assoc_opt name env.locals) with
      | false, Some v -> Ok v
      | _ -> (
          match resolve_name env ~absolute name with
          | Some v -> Ok v
          | None -> failf e.loc "undeclared reference to '%s'" name))
  | Select { operand; field; field_loc } -> (
      match resolve_dotted env e with
      | Some r -> r
      | None ->
          let* v = eval env operand in
          select env field_loc v field)
  | Index { operand; index } ->
      let* v = eval env operand in
      let* i = eval env index in
      with_loc e.loc (index_value v i)
  | Unary (Not, x) -> (
      let* v = eval env x in
      match v with V.Bool b -> Ok (V.Bool (not b)) | v -> with_loc e.loc (no_overload "!_" [ v ]))
  | Unary (Neg, x) -> (
      let* v = eval env x in
      match v with
      | V.Int i -> if i = Int64.min_int then fail e.loc "integer overflow" else Ok (V.Int (Int64.neg i))
      | V.Double d -> Ok (V.Double (-.d))
      | V.Duration d -> Ok (V.Duration (Time.neg_duration d))
      | v -> with_loc e.loc (no_overload "-_" [ v ]))
  | Binary (And, a, b) -> logical env e.loc ~absorbing:false a b
  | Binary (Or, a, b) -> logical env e.loc ~absorbing:true a b
  | Binary (((Eq | Ne | Lt | Le | Gt | Ge | In) as op), a, b) ->
      let* x = eval env a in
      let* y = eval env b in
      with_loc e.loc (relation op x y)
  | Binary (op, a, b) ->
      let* x = eval env a in
      let* y = eval env b in
      with_loc e.loc (binary_arith op x y)
  | Conditional { cond; if_true; if_false } -> (
      let* c = eval env cond in
      match c with
      | V.Bool true -> eval env if_true
      | V.Bool false -> eval env if_false
      | v -> with_loc cond.loc (no_overload "_?_:_" [ v ]))
  | List xs ->
      let* vs = eval_list env xs in
      Ok (V.List (Array.of_list vs))
  | Map entries -> (
      let* kvs =
        List.fold_right
          (fun { key; value; _ } acc ->
            let* acc = acc in
            let* k = eval env key in
            let* v = eval env value in
            Ok ((k, v, key.loc) :: acc))
          entries (Ok [])
      in
      match V.map_of_list (List.map (fun (k, v, _) -> (k, v)) kvs) with
      | Ok m -> Ok (V.Map m)
      | Error (`Bad_key k) ->
          let loc = List.find (fun (k', _, _) -> k' == k) kvs |> fun (_, _, l) -> l in
          failf loc "unsupported map key type '%s'" (V.type_name k)
      | Error (`Duplicate k) ->
          let loc =
            List.filter (fun (k', _, _) -> V.equal k k') kvs |> List.rev |> List.hd |> fun (_, _, l) -> l
          in
          failf loc "Failed with repeated key: %s" (V.to_string k))
  | Struct { absolute; type_name; fields } -> (
      let name = String.concat "." type_name in
      match
        List.find_opt (Message.is_type_name env.types) (candidates env ~absolute name)
      with
      | None -> failf e.loc "unknown message type '%s'" name
      | Some full_name ->
          let* inits =
            List.fold_right
              (fun { field; init; _ } acc ->
                let* acc = acc in
                let* v = eval env init in
                Ok ((field, v) :: acc))
              fields (Ok [])
          in
          with_loc e.loc (Message.make env.types full_name inits))
  | Call { absolute = false; fn = "has"; args = [ arg ] } -> has env e arg
  | Call { absolute = false; fn = "has"; _ } ->
      fail e.loc "has() takes a single field selection, as in has(a.b)"
  | Method_call { target; fn; args; _ } -> (
      match macro env e target fn args with
      | Some r -> r
      | None -> (
          match qualified_function env target fn with
          | Some name ->
              let* vs = eval_list env args in
              call env e.loc ~receiver:false name vs
          | None ->
              let* t = eval env target in
              let* vs = eval_list env args in
              call env e.loc ~receiver:true fn (t :: vs)))
  | Call { absolute; fn; args } ->
      let* vs = eval_list env args in
      let name =
        if absolute then fn
        else
          match
            List.find_opt (fun c -> String_map.mem c env.functions) (candidates env ~absolute fn)
          with
          | Some c -> c
          | None -> fn
      in
      call env e.loc ~receiver:false name vs

and const = function
  | Ast.Null -> V.Null
  | Bool b -> V.Bool b
  | Int i -> V.Int i
  | Uint u -> V.Uint u
  | Double d -> V.Double d
  | String s -> V.String s
  | Bytes b -> V.Bytes b

and eval_list env xs =
  List.fold_right
    (fun x acc ->
      let* acc = acc in
      let* v = eval env x in
      Ok (v :: acc))
    xs (Ok [])

(* A dotted name [a.b.c] resolves to the longest prefix that names a
   variable (or type), then selects the remaining fields from it; a name
   rooted in a comprehension variable is just field selection. [None] means
   "not a dotted name, or rooted in a local": evaluate normally. *)
and resolve_dotted env e =
  match dotted e with
  | None -> None
  | Some (false, root :: _) when List.mem_assoc root env.locals -> None
  | Some (absolute, names) ->
      let rec try_prefix k =
        if k = 0 then None
        else
          let prefix = String.concat "." (List.filteri (fun i _ -> i < k) names) in
          match resolve_name env ~absolute prefix with
          | None -> try_prefix (k - 1)
          | Some v ->
              let rest = List.filteri (fun i _ -> i >= k) names in
              Some (select_path env e v k rest)
      in
      (match try_prefix (List.length names) with
      | Some r -> Some r
      | None -> Some (failf e.loc "undeclared reference to '%s'" (String.concat "." names)))

(* Select [rest] from [v]; the locations come from the select nodes of [e]
   for the fields after the first [k] names. *)
and select_path env e v k rest =
  let rec field_locs e acc =
    match e.desc with
    | Select { operand; field_loc; _ } -> field_locs operand (field_loc :: acc)
    | _ -> acc
  in
  let locs = field_locs e [] in
  let locs = List.filteri (fun i _ -> i >= k - 1) locs in
  List.fold_left2
    (fun acc field loc ->
      let* v = acc in
      select env loc v field)
    (Ok v) rest
    (if List.length locs = List.length rest then locs else List.map (fun _ -> e.loc) rest)

(* [pkg.fn(args)] where [pkg.fn] is a registered function and [pkg] is not
   a variable. *)
and qualified_function env target fn =
  match dotted target with
  | Some (false, root :: _) when List.mem_assoc root env.locals -> None
  | Some (absolute, names) -> (
      let name = String.concat "." names ^ "." ^ fn in
      match List.find_opt (fun c -> String_map.mem c env.functions) (candidates env ~absolute name) with
      | Some c when resolve_name env ~absolute (List.hd names) = None -> Some c
      | _ -> None)
  | None -> None

and call env loc ~receiver name args =
  match String_map.find_opt name env.functions with
  | Some f -> with_loc loc (f args)
  | None ->
      if is_builtin_name name then with_loc loc (builtin ~receiver name args)
      else failf loc "undeclared function '%s'" name

and index_value v i =
  match (v, i) with
  | V.List xs, (V.Int _ | V.Uint _ | V.Double _) -> (
      let n = Array.length xs in
      let idx =
        match i with
        | V.Int k -> Some k
        | V.Uint k -> if Int64.compare k 0L < 0 then None else Some k
        | V.Double d when Float.is_integer d && Float.abs d < two_63 -> Some (Int64.of_float d)
        | _ -> None
      in
      match idx with
      | Some k when Int64.compare k 0L >= 0 && Int64.compare k (Int64.of_int n) < 0 ->
          Ok xs.(Int64.to_int k)
      | Some k -> Error (Printf.sprintf "index out of range: %Ld" k)
      | None -> Error ("invalid list index " ^ V.to_string i))
  | V.Map m, _ -> (
      match V.map_find m i with Some x -> Ok x | None -> Error ("no such key: " ^ V.to_string i))
  | _ -> no_overload "_[_]" [ v; i ]

(* && and || are commutative: an operand that decides the result wins over
   an error in the other one. *)
and logical env loc ~absorbing a b =
  let decides = function V.Bool x -> x = absorbing | _ -> false in
  let x = eval env a in
  match x with
  | Ok v when decides v -> Ok v
  | _ -> (
      let y = eval env b in
      match (x, y) with
      | _, Ok v when decides v -> Ok v
      | Ok (V.Bool _), Ok (V.Bool _) -> Ok (V.Bool (not absorbing))
      | Error err, _ -> Error err
      | _, Error err -> Error err
      | Ok v, Ok w -> with_loc loc (no_overload (if absorbing then "_||_" else "_&&_") [ v; w ]))

and has env e arg =
  match arg.desc with
  | Select { operand; field; _ } -> (
      let* v = eval env operand in
      match v with
      | V.Map m -> Ok (V.Bool (V.map_find m (V.String field) <> None))
      | V.Message m -> with_loc e.loc (Result.map (fun b -> V.Bool b) (Message.has m field))
      | v -> failf e.loc "has() is not supported on values of type '%s'" (V.type_name v))
  | _ -> fail arg.loc "has() takes a field selection, as in has(a.b)"

(* Macros. One variable: [e.all(x, p)], [e.exists(x, p)],
   [e.exists_one(x, p)] (also [existsOne]), [e.filter(x, p)], [e.map(x, t)],
   [e.map(x, p, t)]; [x] ranges over list elements or map keys.
   Two variables: [e.all(i, v, p)], [e.exists(i, v, p)],
   [e.existsOne(i, v, p)], [e.transformList(i, v, [p,] t)],
   [e.transformMap(i, v, [p,] t)]; [i, v] range over index and element, or
   key and value. Anything else is an ordinary call. *)
and macro env e target fn args =
  let ident = function
    | { desc = Ident { absolute = false; name }; _ } -> Some name
    | _ -> None
  in
  let quantifier = [ "all"; "exists"; "exists_one"; "existsOne" ] in
  let shape =
    match (List.map ident args, args) with
    | [ Some x; _ ], [ _; p ] when List.mem fn quantifier || fn = "filter" -> Some ([ x ], Some p, None)
    | [ Some x; _ ], [ _; t ] when fn = "map" -> Some ([ x ], None, Some t)
    | [ Some x; _; _ ], [ _; p; t ] when fn = "map" -> Some ([ x ], Some p, Some t)
    | [ Some i; Some v; _ ], [ _; _; p ] when List.mem fn quantifier -> Some ([ i; v ], Some p, None)
    | [ Some i; Some v; _ ], [ _; _; t ] when fn = "transformList" || fn = "transformMap" ->
        Some ([ i; v ], None, Some t)
    | [ Some i; Some v; _; _ ], [ _; _; p; t ] when fn = "transformList" || fn = "transformMap" ->
        Some ([ i; v ], Some p, Some t)
    | _ -> None
  in
  match shape with
  | None -> None
  | Some (vars, pred, transform) ->
      Some
        (let* range = eval env target in
         (* each item: the variable bindings, and the value [filter] keeps *)
         let* items =
           match (range, vars) with
           | V.List xs, [ x ] -> Ok (Array.to_list (Array.map (fun v -> ([ (x, v) ], v)) xs))
           | V.Map m, [ x ] -> Ok (List.map (fun (k, _) -> ([ (x, k) ], k)) (V.map_bindings m))
           | V.List xs, [ i; v ] ->
               Ok (List.mapi (fun n x -> ([ (i, V.Int (Int64.of_int n)); (v, x) ], x)) (Array.to_list xs))
           | V.Map m, [ k; v ] -> Ok (List.map (fun (key, x) -> ([ (k, key); (v, x) ], key)) (V.map_bindings m))
           | v, _ -> failf target.loc "%s() cannot range over values of type '%s'" fn (V.type_name v)
         in
         let eval_with binds expr = eval { env with locals = List.rev_append binds env.locals } expr in
         let predicate binds expr =
           match eval_with binds expr with
           | Ok (V.Bool b) -> Ok b
           | Ok v -> with_loc expr.loc (no_overload fn [ v ])
           | Error err -> Error err
         in
         let keep binds = match pred with None -> Ok true | Some p -> predicate binds p in
         match (fn, pred, transform) with
         | ("all" | "exists"), Some p, None ->
             let absorbing = fn = "exists" in
             (* the deciding value wins over errors; otherwise the first error *)
             let rec go first_error = function
               | [] -> ( match first_error with Some err -> Error err | None -> Ok (V.Bool (not absorbing)))
               | (binds, _) :: rest -> (
                   match predicate binds p with
                   | Ok b when b = absorbing -> Ok (V.Bool absorbing)
                   | Ok _ -> go first_error rest
                   | Error err -> go (if first_error = None then Some err else first_error) rest)
             in
             go None items
         | ("exists_one" | "existsOne"), Some p, None ->
             let rec go count = function
               | [] -> Ok (V.Bool (count = 1))
               | (binds, _) :: rest ->
                   let* b = predicate binds p in
                   go (if b then count + 1 else count) rest
             in
             go 0 items
         | "filter", Some p, None ->
             let rec go acc = function
               | [] -> Ok (V.List (Array.of_list (List.rev acc)))
               | (binds, x) :: rest ->
                   let* b = predicate binds p in
                   go (if b then x :: acc else acc) rest
             in
             go [] items
         | ("map" | "transformList" | "transformMap"), _, Some t ->
             let rec go acc = function
               | [] -> Ok (List.rev acc)
               | (binds, _) :: rest ->
                   let* b = keep binds in
                   if b then
                     let* v = eval_with binds t in
                     go ((snd (List.hd binds), v) :: acc) rest
                   else go acc rest
             in
             let* results = go [] items in
             if fn = "transformMap" then
               match V.map_of_list results with
               | Ok m -> Ok (V.Map m)
               | Error _ -> fail e.loc "transformMap() produced an invalid map"
             else Ok (V.List (Array.of_list (List.map snd results)))
         | _ -> failf e.loc "invalid arguments to %s()" fn)

let no_vars _ = None

let eval ?(vars = no_vars) ?(functions = []) ?(container = "") ?(types = Types.empty) expr =
  let env =
    {
      types;
      lookup = vars;
      functions = String_map.of_seq (List.to_seq functions);
      container = (if container = "" then [] else String.split_on_char '.' container);
      locals = [];
    }
  in
  eval env expr
