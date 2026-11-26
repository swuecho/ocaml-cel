(** Protocol buffer schemas, as the evaluator needs them.

    These are plain data: the [cel-proto] library builds them from [.proto]
    files, but they can also be written by hand. Names are fully qualified
    without a leading dot, e.g. ["google.protobuf.Timestamp"]. *)

module String_map : Map.S with type key = string
module Int_map : Map.S with type key = int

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

type kind =
  | Singular of element
  | Repeated of element
  | Map of scalar * element  (** key type, value type *)

(** A proto2 [[default = ...]]. *)
type default =
  | Default_int of int64
  | Default_uint of int64
  | Default_float of float
  | Default_bool of bool
  | Default_string of string
  | Default_bytes of string
  | Default_enum of string  (** the enum value's name *)

type field = {
  name : string;
  number : int;
  kind : kind;
  presence : bool;
      (** Whether the field tracks presence: proto2 singular fields, proto3
          [optional], oneof members and message-typed fields. Without
          presence, a field holding its type's zero value is unset. *)
  oneof : string option;
  default : default option;
  packed : bool option;  (** an explicit [[packed = ...]] option *)
}

type syntax = Proto2 | Proto3

type message = private {
  full_name : string;
  syntax : syntax;
  fields : field list;
  by_name : field String_map.t;
  by_number : field Int_map.t;
}

type enum = { enum_name : string; values : (string * int) list }

val field :
  ?presence:bool ->
  ?oneof:string ->
  ?default:default ->
  ?packed:bool ->
  name:string ->
  number:int ->
  kind ->
  field
(** [presence] is forced on for oneof members and singular message
    fields. *)

val message : ?syntax:syntax -> string -> field list -> message
val enum : string -> (string * int) list -> enum
val find_field : message -> string -> field option
val find_field_number : message -> int -> field option
val scalar_name : scalar -> string
val element_name : element -> string
