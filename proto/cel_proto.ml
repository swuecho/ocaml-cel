(* Protocol buffer support for Cel: schemas loaded from .proto files with
   ocaml-protoc's compiler library, and the binary wire format with pbrt. *)

open Ocaml_protoc_compiler_lib
module D = Cel.Descriptor
module V = Cel.Value
module Tt = Pb_typing_type_tree
module Pt = Pb_parsing_parse_tree

let errorf fmt = Printf.ksprintf (fun s -> Error s) fmt

(* Loading schemas *)

let scalar_of_builtin = function
  | `Double -> D.Double
  | `Float -> D.Float
  | `Int32 -> D.Int32
  | `Int64 -> D.Int64
  | `Uint32 -> D.Uint32
  | `Uint64 -> D.Uint64
  | `Sint32 -> D.Sint32
  | `Sint64 -> D.Sint64
  | `Fixed32 -> D.Fixed32
  | `Fixed64 -> D.Fixed64
  | `Sfixed32 -> D.Sfixed32
  | `Sfixed64 -> D.Sfixed64
  | `Bool -> D.Bool
  | `String -> D.String
  | `Bytes -> D.Bytes

let full_name (t : _ Tt.proto_type) =
  let name = match t.spec with Tt.Message m -> m.message_name | Tt.Enum e -> e.enum_name in
  String.concat "." (t.scope.packages @ t.scope.message_names @ [ name ])

let packed_option options =
  match Pb_option.get options (Pb_option.Simple_name "packed") with
  | Some (Pb_option.Scalar_value (Pb_option.Constant_bool b)) -> Some b
  | _ -> None

let default_of_constant scalar = function
  | None -> None
  | Some c -> (
      match (c, scalar) with
      | Pb_option.Constant_int i, Some (D.Uint32 | D.Uint64 | D.Fixed32 | D.Fixed64) ->
          Some (D.Default_uint (Int64.of_int i))
      | Pb_option.Constant_int i, Some (D.Double | D.Float) -> Some (D.Default_float (float_of_int i))
      | Pb_option.Constant_int i, _ -> Some (D.Default_int (Int64.of_int i))
      | Pb_option.Constant_float f, _ -> Some (D.Default_float f)
      | Pb_option.Constant_bool b, _ -> Some (D.Default_bool b)
      | Pb_option.Constant_string s, Some D.Bytes -> Some (D.Default_bytes s)
      | Pb_option.Constant_string s, _ -> Some (D.Default_string s)
      | Pb_option.Constant_literal l, None -> Some (D.Default_enum l)
      | Pb_option.Constant_literal l, Some (D.Double | D.Float) -> (
          match String.lowercase_ascii l with
          | "inf" -> Some (D.Default_float Float.infinity)
          | "-inf" -> Some (D.Default_float Float.neg_infinity)
          | "nan" -> Some (D.Default_float Float.nan)
          | _ -> None)
      | Pb_option.Constant_literal _, _ -> None)

let types_of_typed parsed (typed : Pb_field_type.resolved Tt.proto) =
  let all = List.concat typed.proto_types in
  let by_id = Hashtbl.create 64 in
  List.iter (fun (t : _ Tt.proto_type) -> Hashtbl.replace by_id t.id t) all;
  let syntax_of_file file =
    match List.find_opt (fun (p : Pt.proto) -> p.proto_file_name = Some file) parsed with
    | Some { Pt.syntax = Some "proto3"; _ } -> D.Proto3
    | Some { Pt.syntax = Some "editions"; _ } -> D.Proto3
    | _ -> D.Proto2
  in
  let element (ft : Pb_field_type.resolved Pb_field_type.t) =
    match ft with
    | `User_defined id -> (
        let t = Hashtbl.find by_id id in
        match t.spec with
        | Tt.Message _ -> D.Message_type (full_name t)
        | Tt.Enum _ -> D.Enum_type (full_name t))
    | #Pb_field_type.builtin_type as b -> D.Scalar (scalar_of_builtin b)
  in
  let scalar_of_element = function D.Scalar s -> Some s | _ -> None in
  let message_of (t : _ Tt.proto_type) (m : _ Tt.message) =
    let syntax = syntax_of_file t.file_name in
    let fields =
      List.concat_map
        (function
          | Tt.Message_field f ->
              let elem = element f.field_type in
              let kind, presence =
                match f.field_parsed.field_label with
                | `Repeated -> (D.Repeated elem, false)
                | `Required -> (D.Singular elem, true)
                | `Optional -> (D.Singular elem, true)
                | `Nolabel -> (D.Singular elem, syntax = D.Proto2)
              in
              [
                D.field ~presence ?packed:(packed_option f.field_options)
                  ?default:(default_of_constant (scalar_of_element elem) f.field_default)
                  ~name:f.field_parsed.field_name ~number:f.field_parsed.field_number kind;
              ]
          | Tt.Message_oneof_field o ->
              List.map
                (fun (f : _ Tt.oneof_field) ->
                  D.field ~oneof:o.oneof_name ~name:f.field_parsed.field_name
                    ~number:f.field_parsed.field_number
                    (D.Singular (element f.field_type)))
                o.oneof_fields
          | Tt.Message_map_field mf ->
              [
                D.field ~name:mf.map_name ~number:mf.map_number
                  (D.Map
                     ( scalar_of_builtin (mf.map_key_type :> Pb_field_type.builtin_type),
                       element mf.map_value_type ));
              ])
        m.message_body
    in
    D.message ~syntax (full_name t) fields
  in
  List.fold_left
    (fun types (t : _ Tt.proto_type) ->
      match t.spec with
      | Tt.Message m -> Cel.Types.add_message types (message_of t m)
      | Tt.Enum e ->
          Cel.Types.add_enum types
            (D.enum (full_name t)
               (List.map (fun (v : Tt.enum_value) -> (v.enum_value_name, v.enum_value_int)) e.enum_values)))
    Cel.Types.empty all

let exn_message = function Failure m -> m | e -> Printexc.to_string e

(* Decoding *)

exception Decode_error of string

let decode_fail fmt = Printf.ksprintf (fun s -> raise (Decode_error s)) fmt

module Dec = Pbrt.Decoder

let read_scalar s d =
  let unsigned32 (`unsigned i) = V.Uint (Int64.logand (Int64.of_int32 i) 0xFFFFFFFFL) in
  let unsigned64 (`unsigned i) = V.Uint i in
  match (s : D.scalar) with
  | Int32 -> V.Int (Int64.of_int32 (Dec.int32_as_varint d))
  | Int64 -> V.Int (Dec.int64_as_varint d)
  | Uint32 -> unsigned32 (Dec.uint32_as_varint d)
  | Uint64 -> unsigned64 (Dec.uint64_as_varint d)
  | Sint32 -> V.Int (Int64.of_int32 (Dec.int32_as_zigzag d))
  | Sint64 -> V.Int (Dec.int64_as_zigzag d)
  | Fixed32 -> unsigned32 (Dec.uint32_as_bits32 d)
  | Fixed64 -> unsigned64 (Dec.uint64_as_bits64 d)
  | Sfixed32 -> V.Int (Int64.of_int32 (Dec.int32_as_bits32 d))
  | Sfixed64 -> V.Int (Dec.int64_as_bits64 d)
  | Float -> V.Double (Dec.float_as_bits32 d)
  | Double -> V.Double (Dec.float_as_bits64 d)
  | Bool -> V.Bool (Dec.bool d)
  | String -> V.String (Dec.string d)
  | Bytes -> V.Bytes (Bytes.to_string (Dec.bytes d))

let packable = function
  | D.Scalar (D.String | D.Bytes) | D.Message_type _ -> false
  | D.Scalar _ | D.Enum_type _ -> true

let rec decode_message types (desc : D.message) d =
  let singular = Hashtbl.create 8 and repeated = Hashtbl.create 8 in
  let push n v = Hashtbl.replace repeated n (v :: Option.value ~default:[] (Hashtbl.find_opt repeated n)) in
  let rec loop () =
    match Dec.key d with
    | None -> ()
    | Some (number, pk) ->
        (match D.find_field_number desc number with
        | None -> Dec.skip d pk
        | Some f -> (
            match f.kind with
            | D.Singular elem ->
                (* a later oneof member replaces an earlier one *)
                (match f.oneof with
                | Some o ->
                    List.iter
                      (fun (g : D.field) -> if g.oneof = Some o then Hashtbl.remove singular g.number)
                      desc.fields
                | None -> ());
                Hashtbl.replace singular number (read_element types elem d)
            | D.Repeated elem ->
                if pk = Pbrt.Bytes && packable elem then
                  List.iter (push number)
                    (List.rev (Dec.packed_fold (fun acc d -> read_element types elem d :: acc) [] d))
                else push number (read_element types elem d)
            | D.Map (kt, vt) ->
                let sub = Dec.nested d in
                let k = ref None and v = ref None in
                let rec entry () =
                  match Dec.key sub with
                  | None -> ()
                  | Some (1, _) ->
                      k := Some (read_scalar kt sub);
                      entry ()
                  | Some (2, _) ->
                      v := Some (read_element types vt sub);
                      entry ()
                  | Some (_, pk) ->
                      Dec.skip sub pk;
                      entry ()
                in
                entry ();
                let key = match !k with Some k -> k | None -> zero_key kt in
                let value =
                  match !v with Some v -> v | None -> default_element types vt
                in
                push number (V.list [ key; value ])));
        loop ()
  in
  loop ();
  let inits =
    List.filter_map
      (fun (f : D.field) ->
        match f.kind with
        | D.Singular _ -> Option.map (fun v -> (f.name, v)) (Hashtbl.find_opt singular f.number)
        | D.Repeated _ ->
            Option.map (fun vs -> (f.name, V.list (List.rev vs))) (Hashtbl.find_opt repeated f.number)
        | D.Map _ ->
            Option.map
              (fun entries ->
                (* later entries win on duplicate keys *)
                let tbl = Hashtbl.create 8 and order = ref [] in
                List.iter
                  (function
                    | V.List [| k; v |] ->
                        let key = V.to_string k in
                        if not (Hashtbl.mem tbl key) then order := (key, k) :: !order;
                        Hashtbl.replace tbl key v
                    | _ -> ())
                  (List.rev entries);
                (f.name, V.map (List.rev_map (fun (key, k) -> (k, Hashtbl.find tbl key)) !order)))
              (Hashtbl.find_opt repeated f.number))
      desc.fields
  in
  match Cel.Message.make types desc.full_name inits with
  | Ok v -> v
  | Error e -> decode_fail "%s" e

and zero_key = function
  | D.Bool -> V.Bool false
  | D.String -> V.String ""
  | D.Uint32 | D.Uint64 | D.Fixed32 | D.Fixed64 -> V.Uint 0L
  | _ -> V.Int 0L

and default_element types = function
  | D.Scalar s -> (
      match s with
      | D.Double | D.Float -> V.Double 0.0
      | D.Bool -> V.Bool false
      | D.String -> V.String ""
      | D.Bytes -> V.Bytes ""
      | s -> zero_key s)
  | D.Enum_type "google.protobuf.NullValue" -> V.Null
  | D.Enum_type _ -> V.Int 0L
  | D.Message_type n -> decode_named types n ""

and read_element types elem d =
  match elem with
  | D.Scalar s -> read_scalar s d
  | D.Enum_type "google.protobuf.NullValue" ->
      ignore (Dec.int32_as_varint d);
      V.Null
  | D.Enum_type _ -> V.Int (Int64.of_int32 (Dec.int32_as_varint d))
  | D.Message_type "google.protobuf.Any" -> decode_any_message types (Dec.nested d)
  | D.Message_type n -> (
      match Cel.Types.find_message types n with
      | Some desc -> decode_message types desc (Dec.nested d)
      | None -> decode_fail "unknown message type '%s'" n)

and decode_any_message types d =
  let url = ref "" and value = ref "" in
  let rec loop () =
    match Dec.key d with
    | None -> ()
    | Some (1, _) ->
        url := Dec.string d;
        loop ()
    | Some (2, _) ->
        value := Bytes.to_string (Dec.bytes d);
        loop ()
    | Some (_, pk) ->
        Dec.skip d pk;
        loop ()
  in
  loop ();
  let name = match String.rindex_opt !url '/' with Some i -> String.sub !url (i + 1) (String.length !url - i - 1) | None -> !url in
  match (Cel.Types.find_message types name, Cel.Types.find_message types "google.protobuf.Any") with
  | None, Some any ->
      (* a type we cannot resolve: keep the Any as it is, compared byte-wise *)
      let fields = D.Int_map.empty in
      let fields = if !url = "" then fields else D.Int_map.add 1 (V.String !url) fields in
      let fields = if !value = "" then fields else D.Int_map.add 2 (V.Bytes !value) fields in
      V.Message { desc = any; fields }
  | _ -> decode_named types name !value

and decode_named types name bytes =
  if name = "google.protobuf.Any" then decode_any_message types (Dec.of_string bytes)
  else
    match Cel.Types.find_message types name with
    | Some desc -> decode_message types desc (Dec.of_string bytes)
    | None -> decode_fail "unknown message type '%s'" name

let guard f =
  match f () with
  | v -> Ok v
  | exception Decode_error e -> Error e
  | exception Dec.Failure e -> Error ("malformed protobuf: " ^ Dec.error_to_string e)
  | exception Failure e -> Error ("malformed protobuf: " ^ e)
  | exception Invalid_argument e -> Error ("malformed protobuf: " ^ e)

let decode types type_name bytes = guard (fun () -> decode_named types type_name bytes)

(* Encoding. Pbrt's encoder writes back to front: payload, then key; fields
   are written in reverse so that they come out in field-number order. *)

module Enc = Pbrt.Encoder

let kind_of_scalar = function
  | D.Int32 | D.Int64 | D.Uint32 | D.Uint64 | D.Sint32 | D.Sint64 | D.Bool -> Pbrt.Varint
  | D.Fixed32 | D.Sfixed32 | D.Float -> Pbrt.Bits32
  | D.Fixed64 | D.Sfixed64 | D.Double -> Pbrt.Bits64
  | D.String | D.Bytes -> Pbrt.Bytes

let kind_of_element = function
  | D.Scalar s -> kind_of_scalar s
  | D.Enum_type _ -> Pbrt.Varint
  | D.Message_type _ -> Pbrt.Bytes

let int64_of = function V.Int i | V.Uint i -> i | _ -> 0L
let float_of = function V.Double d -> d | _ -> 0.0

let write_scalar s v e =
  let i = int64_of v in
  match (s : D.scalar) with
  | Int32 | Int64 -> Enc.int64_as_varint i e
  | Uint32 | Uint64 -> Enc.uint64_as_varint (`unsigned i) e
  | Sint32 -> Enc.int32_as_zigzag (Int64.to_int32 i) e
  | Sint64 -> Enc.int64_as_zigzag i e
  | Fixed32 -> Enc.uint32_as_bits32 (`unsigned (Int64.to_int32 i)) e
  | Sfixed32 -> Enc.int32_as_bits32 (Int64.to_int32 i) e
  | Fixed64 -> Enc.uint64_as_bits64 (`unsigned i) e
  | Sfixed64 -> Enc.int64_as_bits64 i e
  | Float -> Enc.float_as_bits32 (float_of v) e
  | Double -> Enc.float_as_bits64 (float_of v) e
  | Bool -> Enc.bool (v = V.Bool true) e
  | String -> Enc.string (match v with V.String s -> s | _ -> "") e
  | Bytes -> Enc.bytes (Bytes.of_string (match v with V.Bytes s -> s | _ -> "")) e

(* The message type an Any packs a CEL value as. *)
let any_type_of = function
  | V.Message m -> Ok m.desc.full_name
  | V.Int _ -> Ok "google.protobuf.Int64Value"
  | V.Uint _ -> Ok "google.protobuf.UInt64Value"
  | V.Double _ -> Ok "google.protobuf.DoubleValue"
  | V.String _ -> Ok "google.protobuf.StringValue"
  | V.Bool _ -> Ok "google.protobuf.BoolValue"
  | V.Bytes _ -> Ok "google.protobuf.BytesValue"
  | V.Timestamp _ -> Ok "google.protobuf.Timestamp"
  | V.Duration _ -> Ok "google.protobuf.Duration"
  | V.Map _ -> Ok "google.protobuf.Struct"
  | V.List _ -> Ok "google.protobuf.ListValue"
  | V.Null -> Ok "google.protobuf.Value"
  | v -> errorf "cannot pack a %s in google.protobuf.Any" (V.type_name v)

exception Encode_error of string

let rec write_message types (desc : D.message) (fields : V.t D.Int_map.t) e =
  List.iter
    (fun (number, v) ->
      match D.find_field_number desc number with
      | None -> ()
      | Some f -> write_field types desc f v e)
    (List.rev (D.Int_map.bindings fields))

and write_field types (desc : D.message) (f : D.field) v e =
  match (f.kind, v) with
  | D.Singular elem, v ->
      write_element types elem v e;
      Enc.key f.number (kind_of_element elem) e
  | D.Repeated elem, V.List xs ->
      let packed =
        packable elem
        && match f.packed with Some p -> p | None -> desc.syntax = D.Proto3
      in
      if packed then (
        Enc.nested
          (fun () e ->
            for i = Array.length xs - 1 downto 0 do
              write_element types elem xs.(i) e
            done)
          () e;
        Enc.key f.number Pbrt.Bytes e)
      else
        for i = Array.length xs - 1 downto 0 do
          write_element types elem xs.(i) e;
          Enc.key f.number (kind_of_element elem) e
        done
  | D.Map (kt, vt), V.Map m ->
      List.iter
        (fun (k, v) ->
          Enc.nested
            (fun () e ->
              write_element types vt v e;
              Enc.key 2 (kind_of_element vt) e;
              write_scalar kt k e;
              Enc.key 1 (kind_of_scalar kt) e)
            () e;
          Enc.key f.number Pbrt.Bytes e)
        (List.rev (V.map_bindings m))
  | _, v -> raise (Encode_error (Printf.sprintf "field '%s' cannot hold %s" f.name (V.type_name v)))

and write_element types elem v e =
  match elem with
  | D.Scalar s -> write_scalar s v e
  | D.Enum_type _ -> Enc.int64_as_varint (int64_of v) e
  | D.Message_type n -> Enc.nested (fun () e -> write_named types n v e) () e

(* The body (without length prefix) of message [name] holding CEL value [v]. *)
and write_named types name v e =
  let lookup n =
    match Cel.Types.find_message types n with
    | Some d -> d
    | None -> raise (Encode_error (Printf.sprintf "unknown message type '%s'" n))
  in
  let write_as n inits = write_message types (lookup n) (fields_of_desc types (lookup n) inits) e in
  match (name, v) with
  | "google.protobuf.Any", V.Message { desc; fields } when desc.full_name = "google.protobuf.Any" ->
      (* an Any we could not unpack: written back as it was *)
      write_message types desc fields e
  | _, V.Message m when name <> "google.protobuf.Any" -> write_message types m.desc m.fields e
  | "google.protobuf.Any", v -> (
      match any_type_of v with
      | Error err -> raise (Encode_error err)
      | Ok inner ->
          let body = Enc.create () in
          write_named types inner v body;
          Enc.string (Enc.to_string body) e;
          Enc.key 2 Pbrt.Bytes e;
          Enc.string ("type.googleapis.com/" ^ inner) e;
          Enc.key 1 Pbrt.Bytes e)
  | ("google.protobuf.Timestamp" | "google.protobuf.Duration"), (V.Timestamp s | V.Duration s) ->
      write_as name [ (1, V.Int s.seconds); (2, V.Int (Int64.of_int s.nanos)) ]
  | "google.protobuf.Struct", V.Map _ -> write_as name [ (1, v) ]
  | "google.protobuf.ListValue", V.List _ -> write_as name [ (1, v) ]
  | "google.protobuf.Value", v ->
      let number, x =
        match v with
        | V.Null -> (1, V.Int 0L)
        | V.Double _ -> (2, v)
        | V.Int i -> (2, V.Double (Int64.to_float i))
        | V.Uint u -> (2, V.Double (V.uint_to_float u))
        | V.String _ -> (3, v)
        | V.Bool _ -> (4, v)
        | V.Map _ -> (5, v)
        | V.List _ -> (6, v)
        | v -> raise (Encode_error ("cannot encode a " ^ V.type_name v ^ " as google.protobuf.Value"))
      in
      let desc = lookup name in
      (match D.find_field_number desc number with Some f -> write_field types desc f x e | None -> ())
  | n, v when Cel.Message.wrapper_scalar n <> None -> write_as n [ (1, v) ]
  | n, v -> raise (Encode_error (Printf.sprintf "cannot encode a %s as %s" (V.type_name v) n))

(* Fields by number, keeping zero values out for fields without presence. *)
and fields_of_desc _types (desc : D.message) inits =
  List.fold_left
    (fun acc (number, v) ->
      match D.find_field_number desc number with
      | Some f when (not f.presence) && (match v with
                                         | V.Int 0L | V.Uint 0L | V.Bool false | V.String "" | V.Bytes "" -> true
                                         | V.Double d -> Int64.bits_of_float d = 0L
                                         | V.Map m -> V.map_size m = 0
                                         | V.List [||] -> true
                                         | _ -> false) ->
          acc
      | Some _ -> D.Int_map.add number v acc
      | None -> acc)
    D.Int_map.empty inits

let encode types v =
  match v with
  | V.Message m -> (
      let e = Enc.create () in
      match write_message types m.desc m.fields e with
      | () -> Ok (Enc.to_string e)
      | exception Encode_error err -> Error err)
  | v -> errorf "only messages can be encoded, not %s" (V.type_name v)

let encode_as types type_name v =
  let e = Enc.create () in
  match write_named types type_name v e with
  | () -> Ok (Enc.to_string e)
  | exception Encode_error err -> Error err

(* Loading *)

let load ?(include_dirs = []) ?(sources = []) files =
  let find name =
    match List.assoc_opt name sources with
    | Some s -> Some (name, s)
    | None -> (
        let rec in_dirs = function
          | [] -> None
          | d :: rest ->
              let p = Filename.concat d name in
              if Sys.file_exists p then Some (name, In_channel.with_open_bin p In_channel.input_all)
              else in_dirs rest
        in
        match in_dirs include_dirs with
        | Some r -> Some r
        | None -> Option.map (fun s -> (name, s)) (List.assoc_opt name Wkt_sources.files))
  in
  let loader name =
    match find name with Some r -> r | None -> failwith (Printf.sprintf "cannot find %s" name)
  in
  let roots = List.map fst Wkt_sources.files @ files in
  match
    let parsed =
      List.fold_left
        (fun acc file ->
          let protos = Pb_parsing.parse_file loader file in
          List.fold_left
            (fun acc (p : Pt.proto) ->
              if List.exists (fun (q : Pt.proto) -> q.proto_file_name = p.proto_file_name) acc then acc
              else acc @ [ p ])
            acc protos)
        [] roots
    in
    (parsed, Pb_typing.perform_typing parsed)
  with
  | parsed, typed ->
      let types = types_of_typed parsed typed in
      Ok (Cel.Types.with_any_decoder types (fun name bytes -> decode types name bytes))
  | exception e -> Error (exn_message e)
