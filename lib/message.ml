(* CEL's view of protocol buffer messages: field access with defaults,
   presence, construction with type checks, and the well-known types, which
   CEL represents as ordinary values. *)

open Descriptor
module V = Value

let ( let* ) = Result.bind
let errorf fmt = Printf.ksprintf (fun s -> Error s) fmt

(* Well-known types *)

let timestamp_name = "google.protobuf.Timestamp"
let duration_name = "google.protobuf.Duration"
let struct_name = "google.protobuf.Struct"
let value_name = "google.protobuf.Value"
let list_value_name = "google.protobuf.ListValue"
let any_name = "google.protobuf.Any"
let null_value_name = "google.protobuf.NullValue"

let wrapper_scalar = function
  | "google.protobuf.BoolValue" -> Some Bool
  | "google.protobuf.BytesValue" -> Some Bytes
  | "google.protobuf.DoubleValue" -> Some Double
  | "google.protobuf.FloatValue" -> Some Float
  | "google.protobuf.Int32Value" -> Some Int32
  | "google.protobuf.Int64Value" -> Some Int64
  | "google.protobuf.StringValue" -> Some String
  | "google.protobuf.UInt32Value" -> Some Uint32
  | "google.protobuf.UInt64Value" -> Some Uint64
  | _ -> None

let is_well_known name =
  wrapper_scalar name <> None
  || List.mem name [ timestamp_name; duration_name; struct_name; value_name; list_value_name; any_name ]

(* Scalars *)

let int32_range i = Int64.compare i (-2147483648L) >= 0 && Int64.compare i 2147483647L <= 0
let to_float32 d = Int32.float_of_bits (Int32.bits_of_float d)

let zero_of_scalar = function
  | Double | Float -> V.Double 0.0
  | Int32 | Int64 | Sint32 | Sint64 | Sfixed32 | Sfixed64 -> V.Int 0L
  | Uint32 | Uint64 | Fixed32 | Fixed64 -> V.Uint 0L
  | Bool -> V.Bool false
  | String -> V.String ""
  | Bytes -> V.Bytes ""

let mismatch expected v = errorf "expected %s, got %s" expected (V.type_name v)

let coerce_scalar s v =
  match (s, v) with
  | (Int32 | Sint32 | Sfixed32), V.Int i ->
      if int32_range i then Ok v else Error "range error: value out of int32 range"
  | (Int64 | Sint64 | Sfixed64), V.Int _ -> Ok v
  | (Uint32 | Fixed32), V.Uint u ->
      if Int64.unsigned_compare u 0xFFFFFFFFL <= 0 then Ok v
      else Error "range error: value out of uint32 range"
  | (Uint64 | Fixed64), V.Uint _ -> Ok v
  | Double, V.Double _ -> Ok v
  | Float, V.Double d ->
      (* out-of-range values saturate to infinity, as a float32 cast does *)
      Ok (V.Double (to_float32 d))
  | Bool, V.Bool _ | String, V.String _ | Bytes, V.Bytes _ -> Ok v
  | _ -> mismatch (scalar_name s) v

let base64 s =
  let alphabet = "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/" in
  let b = Buffer.create ((String.length s + 2) / 3 * 4) in
  let n = String.length s in
  let byte i = if i < n then Char.code s.[i] else 0 in
  let rec go i =
    if i < n then (
      let x = (byte i lsl 16) lor (byte (i + 1) lsl 8) lor byte (i + 2) in
      Buffer.add_char b alphabet.[(x lsr 18) land 63];
      Buffer.add_char b alphabet.[(x lsr 12) land 63];
      Buffer.add_char b (if i + 1 < n then alphabet.[(x lsr 6) land 63] else '=');
      Buffer.add_char b (if i + 2 < n then alphabet.[x land 63] else '=');
      go (i + 3))
  in
  go 0;
  Buffer.contents b

let lower_camel s =
  let b = Buffer.create (String.length s) in
  let up = ref false in
  String.iter
    (fun c ->
      if c = '_' then up := true
      else (
        Buffer.add_char b (if !up then Char.uppercase_ascii c else c);
        up := false))
    s;
  Buffer.contents b

(* Integers beyond 2^53 lose precision as JSON numbers: protobuf's JSON
   mapping writes them as strings. *)
let max_safe = 9007199254740991L

(* google.protobuf.Value holds JSON: numbers are doubles, keys strings;
   other values take their protobuf JSON form. *)
let rec json v =
  match v with
  | V.Null | V.Bool _ | V.String _ | V.Double _ -> Ok v
  | V.Int i ->
      if Int64.compare (Int64.abs i) max_safe <= 0 && i <> Int64.min_int then Ok (V.Double (Int64.to_float i))
      else Ok (V.String (Int64.to_string i))
  | V.Uint u ->
      if Int64.unsigned_compare u max_safe <= 0 then Ok (V.Double (Int64.to_float u))
      else Ok (V.String (Printf.sprintf "%Lu" u))
  | V.Bytes b -> Ok (V.String (base64 b))
  | V.Timestamp t -> Ok (V.String (Time.timestamp_to_string t))
  | V.Duration d -> Ok (V.String (Time.duration_to_string d))
  | V.Message { desc; fields } when desc.full_name = "google.protobuf.Empty" && Int_map.is_empty fields ->
      Ok (V.Map V.empty_map)
  | V.Message { desc; fields } when desc.full_name = "google.protobuf.FieldMask" ->
      let paths =
        match Int_map.find_opt 1 fields with
        | Some (V.List xs) ->
            Array.to_list xs |> List.filter_map (function V.String p -> Some (lower_camel p) | _ -> None)
        | _ -> []
      in
      Ok (V.String (String.concat "," paths))
  | V.List xs ->
      let* ys =
        Array.fold_right
          (fun x acc ->
            let* acc = acc in
            let* y = json x in
            Ok (y :: acc))
          xs (Ok [])
      in
      Ok (V.list ys)
  | V.Map m -> json_struct m
  | v -> errorf "%s cannot be converted to google.protobuf.Value" (V.type_name v)

and json_struct m =
  let* entries =
    List.fold_right
      (fun (k, x) acc ->
        let* acc = acc in
        match k with
        | V.String _ ->
            let* y = json x in
            Ok ((k, y) :: acc)
        | k -> errorf "google.protobuf.Struct keys must be strings, got %s" (V.type_name k))
      (V.map_bindings m) (Ok [])
  in
  Ok (V.map entries)

(* A value for one element of a field: [Ok None] means "unset" (null
   assigned to a message field). *)
let coerce_element types elem v =
  match (elem, v) with
  | Scalar s, _ -> Result.map Option.some (coerce_scalar s v)
  | Enum_type n, (V.Null | V.Int 0L) when n = null_value_name -> Ok (Some V.Null)
  | Enum_type n, V.Int i when n <> null_value_name ->
      if int32_range i then Ok (Some v) else Error "range error: enum value out of int32 range"
  | Enum_type n, _ -> mismatch n v
  | Message_type n, V.Null when n = struct_name || n = list_value_name ->
      Error "unsupported field type: null cannot be assigned to a Struct or ListValue field"
  | Message_type n, V.Null when n = value_name || n = any_name -> Ok (Some V.Null)
  | Message_type _, V.Null -> Ok None
  | Message_type n, _ -> (
      match wrapper_scalar n with
      | Some s -> Result.map Option.some (coerce_scalar s v)
      | None -> (
          match (v, n) with
          | V.Timestamp _, _ when n = timestamp_name -> Ok (Some v)
          | V.Duration _, _ when n = duration_name -> Ok (Some v)
          | V.Map m, _ when n = struct_name -> Result.map Option.some (json_struct m)
          | V.List _, _ when n = list_value_name -> Result.map Option.some (json v)
          | _, _ when n = value_name -> Result.map Option.some (json v)
          | _, _ when n = any_name -> Ok (Some v)
          | V.Message m, _ when m.desc.full_name = n -> Ok (Some v)
          | _ -> (
              ignore types;
              mismatch n v)))

let is_zero = function
  | V.Int 0L | V.Uint 0L | V.Bool false | V.String "" | V.Bytes "" | V.Null -> true
  | V.Double d -> Int64.equal (Int64.bits_of_float d) 0L
  | _ -> false

(* The stored form of [v] in [field], or [None] when it leaves the field
   unset. *)
let field_value types field v =
  let in_field r = Result.map_error (fun e -> Printf.sprintf "field '%s': %s" field.name e) r in
  in_field
    (match field.kind with
    | Singular elem -> (
        let* x = coerce_element types elem v in
        match (x, elem) with
        | Some x, (Scalar _ | Enum_type _) when (not field.presence) && is_zero x -> Ok None
        | _ -> Ok x)
    | Repeated elem -> (
        match v with
        | V.List xs ->
            let* ys =
              Array.fold_right
                (fun x acc ->
                  let* acc = acc in
                  match coerce_element types elem x with
                  | Ok (Some y) -> Ok (y :: acc)
                  | Ok None -> Ok acc (* a null message is dropped *)
                  | Error e -> Error e)
                xs (Ok [])
            in
            if ys = [] then Ok None else Ok (Some (V.list ys))
        | v -> mismatch "list" v)
    | Map (key, elem) -> (
        match v with
        | V.Map m ->
            let* entries =
              List.fold_right
                (fun (k, x) acc ->
                  let* acc = acc in
                  let* k = coerce_scalar key k in
                  match coerce_element types elem x with
                  | Ok (Some y) -> Ok ((k, y) :: acc)
                  | Ok None -> Ok acc (* a null message is dropped *)
                  | Error e -> Error e)
                (V.map_bindings m) (Ok [])
            in
            if entries = [] then Ok None
            else (
              match V.map_of_list entries with
              | Ok m -> Ok (Some (V.Map m))
              | Error _ -> Error "duplicate map key")
        | v -> mismatch "map" v))

(* Defaults for unset fields *)

let enum_default types (field : field) name (desc : message) =
  match field.default with
  | Some (Default_enum v) -> (
      match Types.find_enum types name with
      | Some e -> ( match List.assoc_opt v e.values with Some n -> n | None -> 0)
      | None -> 0)
  | _ -> (
      match (desc.syntax, Types.find_enum types name) with
      | Proto2, Some { values = (_, n) :: _; _ } -> n
      | _ -> 0)

let empty_message desc = V.Message { desc; fields = Int_map.empty }

let default_value types (desc : message) field =
  match field.kind with
  | Repeated _ -> Ok (V.List [||])
  | Map _ -> Ok (V.Map V.empty_map)
  | Singular (Scalar s) -> (
      match field.default with
      | None -> Ok (zero_of_scalar s)
      | Some (Default_int i) -> Ok (V.Int i)
      | Some (Default_uint u) -> Ok (V.Uint u)
      | Some (Default_float f) -> Ok (V.Double (if s = Float then to_float32 f else f))
      | Some (Default_bool b) -> Ok (V.Bool b)
      | Some (Default_string x) -> Ok (V.String x)
      | Some (Default_bytes x) -> Ok (V.Bytes x)
      | Some (Default_enum _) -> Ok (zero_of_scalar s))
  | Singular (Enum_type n) when n = null_value_name -> Ok V.Null
  | Singular (Enum_type n) -> Ok (V.Int (Int64.of_int (enum_default types field n desc)))
  | Singular (Message_type n) -> (
      if wrapper_scalar n <> None || n = value_name || n = any_name then Ok V.Null
      else if n = struct_name then Ok (V.Map V.empty_map)
      else if n = list_value_name then Ok (V.List [||])
      else if n = timestamp_name then Ok (V.Timestamp { seconds = 0L; nanos = 0 })
      else if n = duration_name then Ok (V.Duration { seconds = 0L; nanos = 0 })
      else
        match Types.find_message types n with
        | Some d -> Ok (empty_message d)
        | None -> errorf "unknown message type '%s'" n)

let no_such_field (m : V.message) name =
  errorf "no such field '%s' in message %s" name m.desc.full_name

let get types (m : V.message) name =
  match find_field m.desc name with
  | None -> no_such_field m name
  | Some f -> (
      match Int_map.find_opt f.number m.fields with
      | Some v -> Ok v
      | None -> default_value types m.desc f)

let has (m : V.message) name =
  match find_field m.desc name with
  | None -> no_such_field m name
  | Some f -> Ok (Int_map.mem f.number m.fields)

(* Construction *)

let set types (desc : message) fields (name, v) =
  match find_field desc name with
  | None -> errorf "no such field '%s' in message %s" name desc.full_name
  | Some f -> (
      let* x = field_value types f v in
      (* setting a oneof member clears the others *)
      let fields =
        match f.oneof with
        | None -> fields
        | Some o ->
            Int_map.filter
              (fun n _ ->
                match find_field_number desc n with Some g -> g.oneof <> Some o | None -> true)
              fields
      in
      match x with Some x -> Ok (Int_map.add f.number x fields) | None -> Ok (Int_map.remove f.number fields))

let of_fields types (desc : message) inits =
  let* fields =
    List.fold_left
      (fun acc init ->
        let* fields = acc in
        set types desc fields init)
      (Ok Int_map.empty) inits
  in
  Ok (V.Message { desc; fields })

let only names inits type_name =
  match List.find_opt (fun (n, _) -> not (List.mem n names)) inits with
  | Some (n, _) -> errorf "no such field '%s' in message %s" n type_name
  | None -> Ok ()

let make_well_known types name inits =
  let get n = List.assoc_opt n inits in
  match wrapper_scalar name with
  | Some s -> (
      let* () = only [ "value" ] inits name in
      match get "value" with None -> Ok (zero_of_scalar s) | Some v -> coerce_scalar s v)
  | None ->
      if name = timestamp_name || name = duration_name then
        let* () = only [ "seconds"; "nanos" ] inits name in
        let* seconds = match get "seconds" with None -> Ok 0L | Some (V.Int i) -> Ok i | Some v -> mismatch "int64" v in
        let* nanos =
          match get "nanos" with
          | None -> Ok 0
          | Some (V.Int i) when int32_range i -> Ok (Int64.to_int i)
          | Some v -> mismatch "int32" v
        in
        let span = { Time.seconds; nanos } in
        if name = duration_name && (nanos <= -1_000_000_000 || nanos >= 1_000_000_000) then
          Error "range error: duration nanos out of range"
        else if name = duration_name
                && ((Int64.compare seconds 0L > 0 && nanos < 0) || (Int64.compare seconds 0L < 0 && nanos > 0))
        then Error "duration seconds and nanos must have the same sign"
        else if name = timestamp_name then
          if Time.valid_timestamp span && nanos >= 0 && nanos < 1_000_000_000 then Ok (V.Timestamp span)
          else Error "timestamp out of range"
        else if Time.valid_duration span then Ok (V.Duration span)
        else Error "duration out of range"
      else if name = struct_name then
        let* () = only [ "fields" ] inits name in
        match get "fields" with
        | None -> Ok (V.Map V.empty_map)
        | Some (V.Map m) -> json_struct m
        | Some v -> mismatch "map" v
      else if name = list_value_name then
        let* () = only [ "values" ] inits name in
        match get "values" with None -> Ok (V.List [||]) | Some (V.List _ as v) -> json v | Some v -> mismatch "list" v
      else if name = value_name then
        match inits with
        | [] -> Ok V.Null
        | [ ("null_value", _) ] -> Ok V.Null
        | [ ("number_value", (V.Double _ as v)) ] | [ ("string_value", (V.String _ as v)) ]
        | [ ("bool_value", (V.Bool _ as v)) ] ->
            Ok v
        | [ ("struct_value", V.Map m) ] -> json_struct m
        | [ ("list_value", (V.List _ as v)) ] -> json v
        | [ (n, v) ] -> (
            match n with
            | "null_value" | "number_value" | "string_value" | "bool_value" | "struct_value" | "list_value" ->
                mismatch n v
            | _ -> errorf "no such field '%s' in message %s" n name)
        | _ -> Error "google.protobuf.Value takes at most one field"
      else
        (* Any *)
        let* () = only [ "type_url"; "value" ] inits name in
        match (get "type_url", get "value") with
        | Some (V.String url), bytes -> (
            let type_name =
              match String.rindex_opt url '/' with
              | Some i -> String.sub url (i + 1) (String.length url - i - 1)
              | None -> url
            in
            let bytes = match bytes with Some (V.Bytes b) -> b | _ -> "" in
            match Types.decode_any types with
            | Some decode -> decode type_name bytes
            | None -> Error "cannot unpack google.protobuf.Any: no decoder installed")
        | _ -> Error "google.protobuf.Any needs a type_url"

let make types name inits =
  if is_well_known name then make_well_known types name inits
  else
    match Types.find_message types name with
    | Some desc -> of_fields types desc inits
    | None -> errorf "unknown message type '%s'" name

let enum_constant types name =
  match String.rindex_opt name '.' with
  | None -> None
  | Some i -> (
      let enum_name = String.sub name 0 i and value = String.sub name (i + 1) (String.length name - i - 1) in
      match Types.find_enum types enum_name with
      | Some e -> Option.map (fun n -> V.Int (Int64.of_int n)) (List.assoc_opt value e.values)
      | None -> None)

let is_type_name types name = is_well_known name || Types.find_message types name <> None
