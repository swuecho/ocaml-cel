(** Protocol buffer messages as CEL sees them.

    Well-known types are converted to CEL values on the way in:
    [google.protobuf.Timestamp] and [Duration] to [Timestamp] / [Duration],
    the wrappers ([Int64Value], ...) to their primitive, or [Null] when unset,
    [Struct] to a map, [ListValue] to a list, [Value] to whatever it holds,
    and [Any] to the message or value packed in it. *)

val make : Types.t -> string -> (string * Value.t) list -> (Value.t, string) result
(** [make types "pkg.Msg" [ (field, value); ... ]] is [pkg.Msg{field: value,
    ...}]: each value is checked against the field's type (ints against the
    field's range, floats rounded to 32 bits, messages by type, ...), [null]
    leaves a message field unset, and a field without presence holding its
    zero value is not stored. For a well-known type the result is the CEL
    value, not a [Message]. *)

val get : Types.t -> Value.message -> string -> (Value.t, string) result
(** Field selection: the field's value, or its default when unset (zero
    values, the proto2 [[default]], an empty list or map, [null] for wrapper
    and [Value] fields, an empty message for other message fields). Errors
    for an undeclared field. *)

val has : Value.message -> string -> (bool, string) result
(** [has(m.f)]: whether the field is set; for repeated and map fields,
    whether it is non-empty. *)

val field_value : Types.t -> Descriptor.field -> Value.t -> (Value.t option, string) result
(** The stored form of a value for a field, as {!make} computes it; [None]
    when it leaves the field unset. *)

val default_value : Types.t -> Descriptor.message -> Descriptor.field -> (Value.t, string) result

val enum_constant : Types.t -> string -> Value.t option
(** ["pkg.Enum.VALUE"] as an [Int]. *)

val is_type_name : Types.t -> string -> bool
(** A message type known to [types], or a well-known type. *)

val is_well_known : string -> bool
val wrapper_scalar : string -> Descriptor.scalar option

val json : Value.t -> (Value.t, string) result
(** Check and convert a value to what a [google.protobuf.Value] can hold:
    ints and uints become doubles; lists and string-keyed maps recursively. *)
