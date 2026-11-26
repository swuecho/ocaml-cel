(** Protocol buffer support for [cel]: message types loaded from [.proto]
    files (with ocaml-protoc's compiler library), and the binary wire format
    (with [pbrt]).

    {[
      let types =
        Cel_proto.load ~include_dirs:[ "proto" ] [ "acme/orders.proto" ] |> Result.get_ok
      in
      let order = Cel_proto.decode types "acme.Order" bytes |> Result.get_ok in
      Cel.evaluate ~types ~vars:(function "order" -> Some order | _ -> None)
        "order.total > 100.0 && has(order.coupon)"
    ]} *)

val load :
  ?include_dirs:string list ->
  ?sources:(string * string) list ->
  string list ->
  (Cel.Types.t, string) result
(** [load files] parses and type-checks [files] and everything they import,
    and returns their message and enum types for {!Cel.eval}'s [~types].

    Files and imports are looked up in [sources] (in-memory
    [(name, contents)] pairs) first, then in [include_dirs]. The well-known
    types ([google/protobuf/timestamp.proto], [any.proto], [duration.proto],
    [empty.proto], [field_mask.proto], [struct.proto], [wrappers.proto]) are
    built in and always loaded.

    Not supported by ocaml-protoc's parser: proto2 [group] fields and
    [extend] blocks nested in messages (extensions in general). *)

val decode : Cel.Types.t -> string -> string -> (Cel.Value.t, string) result
(** [decode types type_name bytes] reads a binary protobuf message. A
    message comes back as [Cel.Value.Message]; a well-known type as its CEL
    value (a [google.protobuf.Timestamp] as a [Timestamp], ...). [Any] fields
    are unpacked using [types]. Unknown fields are dropped. *)

val encode : Cel.Types.t -> Cel.Value.t -> (string, string) result
(** Write a [Cel.Value.Message] in the binary format. Repeated scalars are
    packed in proto3 (unless [[packed = false]]) and not in proto2 (unless
    [[packed = true]]). *)

val encode_as : Cel.Types.t -> string -> Cel.Value.t -> (string, string) result
(** [encode_as types type_name v] writes [v] as a message of type
    [type_name]; for well-known types, from their CEL value (e.g.
    [encode_as types "google.protobuf.Int64Value" (Int 5L)]). *)
