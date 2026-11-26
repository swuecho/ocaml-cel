(** CEL runtime values. *)

type key
(** A map key: a bool, int, uint or string. An int and a uint with the same
    value are the same key. *)

module Key_map : Map.S with type key = key

type t =
  | Null
  | Bool of bool
  | Int of int64
  | Uint of int64  (** unsigned, in the bits of an [int64] *)
  | Double of float
  | String of string  (** UTF-8 *)
  | Bytes of string
  | List of t array  (** never mutated *)
  | Map of map
  | Timestamp of Time.timestamp
  | Duration of Time.duration
  | Type of string
      (** A type value, such as [int], [list] or [google.protobuf.Timestamp],
          named as {!type_name} names it. *)
  | Message of message
      (** A protocol buffer message (see {!Message}). Well-known types never
          appear here: they are converted to CEL values ([Timestamp],
          [Duration], wrappers to their primitive or [Null], [Struct] to a
          map, [Value] to the value, [ListValue] to a list, [Any] to the
          value it holds). *)

and map = private { index : t Key_map.t; order : key list  (** insertion order *) }

and message = {
  desc : Descriptor.message;
  fields : t Descriptor.Int_map.t;
      (** The set fields, by number, in CEL form: ints as [Int]/[Uint],
          floats as [Double], enums as [Int], repeated fields as [List], map
          fields as [Map], message fields as [Message] or a well-known-type
          value. Unset fields, and fields without presence holding their zero
          value, are absent. Build these with {!Message.make} rather than by
          hand. *)
}

val list : t list -> t

val map : (t * t) list -> t
(** A map, keeping the order of the entries for iteration and printing.
    @raise Invalid_argument on a duplicate key or a key that is not a bool,
    int, uint or string. *)

val map_of_list : (t * t) list -> (map, [ `Bad_key of t | `Duplicate of t ]) result
val empty_map : map
val map_size : map -> int

val map_find : map -> t -> t option
(** Lookup with CEL's numeric equality: [1], [1u] and [1.0] find the same
    entry. *)

val map_bindings : map -> (t * t) list
(** In insertion order. *)

val type_name : t -> string
(** [int], [string], [list], [map], [null_type],
    [google.protobuf.Timestamp], ... *)

val equal : t -> t -> bool
(** CEL's heterogeneous equality ([==]): numbers compare by value across
    [int], [uint] and [double]; NaN is not equal to anything; values of
    different types are unequal; lists, maps and messages compare
    element-wise (messages: same type and same set fields). *)

val compare : t -> t -> (int option, unit) result
(** CEL ordering: [Error ()] when the two values cannot be ordered (no
    matching overload), [Ok None] when a NaN is involved. Ints and uints
    compared with doubles are converted to double first. *)

val uint_to_float : int64 -> float
(** The nearest double to an unsigned 64-bit integer. *)

val format_double : float -> string
(** As [string(double)] formats it: the shortest digits that read back as
    the same double, e.g. ["1"], ["0.1"], ["1e+21"]. *)

val to_string : t -> string
(** A CEL-like rendering, e.g. [{"a": [1, 2u, 3.0]}], for display. *)

val pp : Format.formatter -> t -> unit

type json =
  [ `Null
  | `Bool of bool
  | `Int of int
  | `Float of float
  | `String of string
  | `List of json list
  | `Assoc of (string * json) list ]
(** The same type as [Yojson.Basic.t], so JSON read with yojson converts
    directly, without a dependency on yojson here. *)

val of_json : json -> t
(** [`Int] becomes [Int], [`Float] becomes [Double]; with CEL's numeric
    equality, comparisons such as [x.score < 90] work either way. Duplicate
    object keys: the last one wins. *)
