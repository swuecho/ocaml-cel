(* Protocol buffer schemas: what the evaluator needs to know about message
   and enum types. See descriptor.mli. *)

module String_map = Map.Make (String)
module Int_map = Map.Make (Int)

type scalar =
  | Double
  | Float
  | Int32
  | Int64
  | Uint32
  | Uint64
  | Sint32
  | Sint64
  | Fixed32
  | Fixed64
  | Sfixed32
  | Sfixed64
  | Bool
  | String
  | Bytes

type element = Scalar of scalar | Message_type of string | Enum_type of string
type kind = Singular of element | Repeated of element | Map of scalar * element

type default =
  | Default_int of int64
  | Default_uint of int64
  | Default_float of float
  | Default_bool of bool
  | Default_string of string
  | Default_bytes of string
  | Default_enum of string

type field = {
  name : string;
  number : int;
  kind : kind;
  presence : bool;
  oneof : string option;
  default : default option;
  packed : bool option;
}

type syntax = Proto2 | Proto3

type message = {
  full_name : string;
  syntax : syntax;
  fields : field list;
  by_name : field String_map.t;
  by_number : field Int_map.t;
}

type enum = { enum_name : string; values : (string * int) list }

let field ?(presence = false) ?oneof ?default ?packed ~name ~number kind =
  (* Message fields and oneof members always track presence. *)
  let presence =
    presence || oneof <> None
    || match kind with Singular (Message_type _) -> true | _ -> false
  in
  { name; number; kind; presence; oneof; default; packed }

let message ?(syntax = Proto3) full_name fields =
  let by_name = List.fold_left (fun m f -> String_map.add f.name f m) String_map.empty fields in
  let by_number = List.fold_left (fun m f -> Int_map.add f.number f m) Int_map.empty fields in
  { full_name; syntax; fields; by_name; by_number }

let enum enum_name values = { enum_name; values }
let find_field m name = String_map.find_opt name m.by_name
let find_field_number m n = Int_map.find_opt n m.by_number

let scalar_name = function
  | Double -> "double"
  | Float -> "float"
  | Int32 -> "int32"
  | Int64 -> "int64"
  | Uint32 -> "uint32"
  | Uint64 -> "uint64"
  | Sint32 -> "sint32"
  | Sint64 -> "sint64"
  | Fixed32 -> "fixed32"
  | Fixed64 -> "fixed64"
  | Sfixed32 -> "sfixed32"
  | Sfixed64 -> "sfixed64"
  | Bool -> "bool"
  | String -> "string"
  | Bytes -> "bytes"

let element_name = function
  | Scalar s -> scalar_name s
  | Message_type n | Enum_type n -> n
