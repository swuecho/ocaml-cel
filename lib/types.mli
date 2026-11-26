(** The protocol buffer types an evaluation knows about: message and enum
    descriptors, by fully qualified name. *)

type t

val empty : t
val add_message : t -> Descriptor.message -> t
val add_enum : t -> Descriptor.enum -> t

val with_any_decoder : t -> (string -> string -> (Value.t, string) result) -> t
(** How to turn the contents of a [google.protobuf.Any] ([type name], [bytes])
    into a value; needed to evaluate [google.protobuf.Any{type_url: ..., value:
    ...}]. [cel-proto] installs one. *)

val find_message : t -> string -> Descriptor.message option
val find_enum : t -> string -> Descriptor.enum option
val messages : t -> Descriptor.message list
val enums : t -> Descriptor.enum list

val decode_any : t -> (string -> string -> (Value.t, string) result) option

val merge : t -> t -> t
(** Union; on a name defined in both, the first wins. *)
