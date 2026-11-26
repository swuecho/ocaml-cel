(* Runs the cel-spec "simple" conformance tests (test/cel-spec/*.textproto)
   through Cel.evaluate.

   Message types come from the cel-spec test protos in cel-spec/proto,
   loaded with cel-proto. A test is skipped when it needs something this
   library does not do: the type-checker, unknowns, optional values,
   extension libraries, or proto2 extensions (which ocaml-protoc cannot
   load). Every other test must pass, except the ones listed in
   [known_failures] with a reason. *)

module T = Textproto
module V = Cel.Value

exception Unsupported of string

let unsupported fmt = Printf.ksprintf (fun s -> raise (Unsupported s)) fmt

let int64_of s =
  match Int64.of_string_opt s with Some i -> i | None -> unsupported "bad int %s" s

let float_of s =
  match String.lowercase_ascii s with
  | "inf" | "infinity" -> Float.infinity
  | "-inf" | "-infinity" -> Float.neg_infinity
  | "nan" -> Float.nan
  | _ -> float_of_string s

let scalar = function T.Scalar s -> s | _ -> unsupported "expected scalar"
let str = function T.Str s -> s | _ -> unsupported "expected string"

module D = Cel.Descriptor

let types =
  match
    Cel_proto.load ~include_dirs:[ "cel-spec/proto" ]
      [
        "cel/expr/conformance/proto3/test_all_types.proto";
        "cel/expr/conformance/proto2/test_all_types.proto";
      ]
  with
  | Error e -> failwith ("loading the conformance protos: " ^ e)
  | Ok t -> (
      (* restore [default = "none"] on proto2 single_bytes, see the .proto *)
      let name = "cel.expr.conformance.proto2.TestAllTypes" in
      match Cel.Types.find_message t name with
      | None -> t
      | Some m ->
          let fields =
            List.map
              (fun (f : D.field) ->
                if f.name = "single_bytes" then { f with default = Some (D.Default_bytes "none") } else f)
              m.fields
          in
          Cel.Types.add_message t (D.message ~syntax:m.syntax name fields))

let type_of_url url =
  match String.rindex_opt url '/' with
  | Some i -> String.sub url (i + 1) (String.length url - i - 1)
  | None -> url

let scalar_of_text (s : D.scalar) node =
  match (s, node) with
  | (D.String | D.Bytes), T.Str x -> if s = D.String then V.String x else V.Bytes x
  | D.Bool, T.Scalar b -> V.Bool (List.mem b [ "true"; "True"; "t"; "1" ])
  | (D.Double | D.Float), T.Scalar f -> V.Double (float_of f)
  | (D.Uint32 | D.Uint64 | D.Fixed32 | D.Fixed64), T.Scalar i -> V.Uint (int64_of ("0u" ^ i))
  | _, T.Scalar i -> V.Int (int64_of i)
  | _ -> unsupported "bad %s literal" (D.scalar_name s)

(* A message in protobuf text format, as a CEL value. *)
let rec message_of_text type_name node =
  if type_name = "google.protobuf.Any" then
    match T.fields node with
    | [ (url, inner) ] when String.contains url '/' -> message_of_text (type_of_url url) inner
    | _ -> (
        (* the raw form: decode the bytes with cel-proto *)
        match (T.str "type_url" node, T.str "value" node) with
        | Some url, value -> (
            match Cel_proto.decode types (type_of_url url) (Option.value value ~default:"") with
            | Ok v -> v
            | Error e -> unsupported "decoding Any: %s" e)
        | None, _ -> unsupported "Any without a type URL")
  else
    let desc =
      match Cel.Types.find_message types type_name with
      | Some d -> d
      | None -> unsupported "unknown message %s" type_name
    in
    let names = List.sort_uniq compare (List.map fst (T.fields node)) in
    let inits =
      List.map
        (fun name ->
          match D.find_field desc name with
          | None -> unsupported "no field %s in %s" name type_name
          | Some f -> (name, field_of_text f (T.all name node)))
        names
    in
    match Cel.Message.make types type_name inits with
    | Ok v -> v
    | Error e -> unsupported "building %s: %s" type_name e

and field_of_text (f : D.field) nodes =
  match f.kind with
  | D.Singular elem -> element_of_text elem (List.nth nodes (List.length nodes - 1))
  | D.Repeated elem -> V.list (List.map (element_of_text elem) nodes)
  | D.Map (k, elem) ->
      V.map
        (List.map
           (fun entry ->
             let key = match T.find "key" entry with Some n -> scalar_of_text k n | None -> unsupported "map key" in
             let value =
               match T.find "value" entry with Some n -> element_of_text elem n | None -> unsupported "map value"
             in
             (key, value))
           nodes)

and element_of_text elem node =
  match elem with
  | D.Scalar s -> scalar_of_text s node
  | D.Enum_type "google.protobuf.NullValue" -> V.Null
  | D.Enum_type n -> (
      match node with
      | T.Scalar x -> (
          match Int64.of_string_opt x with
          | Some i -> V.Int i
          | None -> (
              match Cel.Message.enum_constant types (n ^ "." ^ x) with
              | Some v -> v
              | None -> unsupported "enum value %s" x))
      | _ -> unsupported "enum literal")
  | D.Message_type n -> message_of_text n node

(* cel.expr.Value -> Cel.Value.t *)
let rec value node =
  match T.fields node with
  | [ ("null_value", _) ] -> V.Null
  | [ ("bool_value", n) ] -> V.Bool (scalar n = "true")
  | [ ("int64_value", n) ] -> V.Int (int64_of (scalar n))
  | [ ("uint64_value", n) ] -> V.Uint (int64_of ("0u" ^ scalar n))
  | [ ("double_value", n) ] -> V.Double (float_of (scalar n))
  | [ ("string_value", n) ] -> V.String (str n)
  | [ ("bytes_value", n) ] -> V.Bytes (str n)
  | [ ("type_value", n) ] -> V.Type (str n)
  | [ ("list_value", n) ] -> V.list (List.map value (T.all "values" n))
  | [ ("map_value", n) ] ->
      V.map
        (List.map
           (fun e ->
             match (T.find "key" e, T.find "value" e) with
             | Some k, Some v -> (value k, value v)
             | _ -> unsupported "bad map entry")
           (T.all "entries" n))
  | [ ("object_value", n) ] -> message_of_text "google.protobuf.Any" n
  | [ ("enum_value", n) ] -> (
      match T.find "value" n with Some (T.Scalar i) -> V.Int (int64_of i) | _ -> V.Int 0L)
  | [] -> unsupported "empty value"
  | (k, _) :: _ -> unsupported "value kind %s" k

(* Type-strict equality, for comparing results with expectations. *)
let rec same a b =
  match (a, b) with
  | V.Double x, V.Double y -> (Float.is_nan x && Float.is_nan y) || x = y
  | V.List xs, V.List ys -> Array.length xs = Array.length ys && Array.for_all2 same xs ys
  | V.Map x, V.Map y ->
      V.map_size x = V.map_size y
      && List.for_all
           (fun (k, v) -> match V.map_find y k with Some w -> same v w | None -> false)
           (V.map_bindings x)
      && List.for_all2 (fun (k, _) (k', _) -> V.type_name k = V.type_name k') (List.sort compare (V.map_bindings x)) (List.sort compare (V.map_bindings y))
  | _ -> V.type_name a = V.type_name b && V.equal a b

type outcome = Pass | Skip of string | Fail of string

(* Files whose tests depend on features outside this library altogether. *)
let skipped_files =
  [
    ("proto2_ext.textproto", "proto2 extensions");
    ("type_deduction.textproto", "type-checker");
    ("bindings_ext.textproto", "extension library");
    ("block_ext.textproto", "extension library");
    ("encoders_ext.textproto", "extension library");
    ("lists_ext.textproto", "extension library");
    ("math_ext.textproto", "extension library");
    ("network_ext.textproto", "extension library");
    ("sets_ext.textproto", "extension library");
    ("string_ext.textproto", "extension library");
  ]

(* "file/section/test" -> reason *)
let known_failures : (string * string) list = []

let run_test file section test =
  let expr = Option.value (T.str "expr" test) ~default:"" in
  try
    let bindings =
      List.map
        (fun b ->
          let key = match T.str "key" b with Some k -> k | None -> unsupported "binding key" in
          match T.find "value" b with
          | Some v -> (
              match T.find "value" v with
              | Some v -> (key, value v)
              | None -> unsupported "binding without a value")
          | None -> unsupported "binding without a value")
        (T.all "bindings" test)
    in
    let expected =
      match (T.find "value" test, T.find "eval_error" test, T.find "typed_result" test) with
      | Some v, _, _ -> `Value (value v)
      | _, Some e, _ -> `Error (List.filter_map (T.str "message") (T.all "errors" e))
      | _, _, Some r -> (
          match T.find "result" r with Some v -> `Value (value v) | None -> unsupported "typed_result")
      | None, None, None ->
          if T.has "unknown" test || T.has "any_unknowns" test then unsupported "unknowns"
          else if T.has "any_eval_errors" test then `Error []
          else `Value (V.Bool true)
    in
    let container = Option.value (T.str "container" test) ~default:"" in
    let vars name = List.assoc_opt name bindings in
    let result = Cel.evaluate ~types ~vars ~container expr in
    match (result, expected) with
    | Ok v, `Value w -> if same v w then Pass else Fail (Printf.sprintf "got %s, expected %s" (V.to_string v) (V.to_string w))
    | Error _, `Error _ -> Pass
    | Ok v, `Error msgs -> Fail (Printf.sprintf "got %s, expected error %s" (V.to_string v) (String.concat "; " msgs))
    | Error e, `Value w ->
        Fail (Printf.sprintf "error %s, expected %s" (Cel.error_to_string e) (V.to_string w))
  with Unsupported reason -> Skip reason
  [@@ocaml.warning "-27"]

let () =
  let dir = "cel-spec" in
  let files =
    Sys.readdir dir |> Array.to_list
    |> List.filter (fun f -> Filename.check_suffix f ".textproto")
    |> List.sort compare
  in
  let verbose = Array.length Sys.argv > 1 && Sys.argv.(1) = "-v" in
  let total_pass = ref 0 and total_skip = ref 0 and unexpected = ref [] and known = ref 0 in
  List.iter
    (fun file ->
      match List.assoc_opt file skipped_files with
      | Some reason -> Printf.printf "%-28s skipped (%s)\n" file reason
      | None ->
          let doc = T.parse_file (Filename.concat dir file) in
          let pass = ref 0 and skip = ref 0 and fail = ref 0 in
          List.iter
            (fun section ->
              let sname = Option.value (T.str "name" section) ~default:"" in
              List.iter
                (fun test ->
                  let tname = Option.value (T.str "name" test) ~default:"" in
                  let id = Printf.sprintf "%s/%s/%s" file sname tname in
                  match run_test file sname test with
                  | Pass ->
                      incr pass;
                      if List.mem_assoc id known_failures then
                        unexpected := (id, "passes but is listed in known_failures") :: !unexpected
                  | Skip reason ->
                      incr skip;
                      if verbose then Printf.printf "  skip %s: %s\n" id reason
                  | Fail msg ->
                      incr fail;
                      if List.mem_assoc id known_failures then incr known
                      else
                        unexpected :=
                          (id, Printf.sprintf "%s\n      expr: %s" msg
                                 (Option.value (T.str "expr" test) ~default:""))
                          :: !unexpected)
                (T.all "test" section))
            (T.all "section" doc);
          total_pass := !total_pass + !pass;
          total_skip := !total_skip + !skip;
          Printf.printf "%-28s %4d passed %4d skipped %4d failed\n" file !pass !skip !fail)
    files;
  Printf.printf "total: %d passed, %d skipped, %d known failures\n" !total_pass !total_skip !known;
  match List.rev !unexpected with
  | [] -> ()
  | xs ->
      List.iter (fun (id, msg) -> Printf.printf "FAIL %s: %s\n" id msg) xs;
      Printf.printf "%d unexpected failures\n" (List.length xs);
      exit 1
