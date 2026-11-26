(** A parser and evaluator for CEL, Google's Common Expression Language.

    {[
      match Cel.parse {|deps["score_fraud"].output.score < 90|} with
      | Ok e -> print_endline (Cel.Ast.to_sexp e)
      | Error err -> prerr_endline (Cel.format_error ~source err)
    ]} *)

(** Source positions. *)
module Position : sig
  type t = Position.t = {
    offset : int;  (** byte offset, from 0 *)
    line : int;  (** from 1 *)
    column : int;  (** from 1, counted in Unicode code points *)
  }

  type loc = Position.loc = { start : t; stop : t }  (** [stop] is just past the end *)

  val none : t
  val no_loc : loc
  val pp : Format.formatter -> t -> unit
  val to_string : t -> string
end

module Ast = Ast

type error = Parser.error = { pos : Position.t; message : string }

val parse : ?max_depth:int -> string -> (Ast.expr, error) result
(** Parse one CEL expression. Only the first error is reported.
    [max_depth] (default {!default_max_depth}) bounds the nesting of
    parenthesized, bracketed and argument expressions, so that hostile input
    cannot exhaust the stack. *)

val default_max_depth : int

val to_string : Ast.expr -> string
(** Print an expression as CEL source with minimal parentheses. Parsing the
    result gives back an equal expression (see {!Ast.equal}). *)

val error_to_string : error -> string
(** ["line:column: message"] *)

val pp_error : Format.formatter -> error -> unit

val format_error : source:string -> error -> string
(** {!error_to_string} followed by the offending line and a caret under the
    error position. *)

(** {1 Evaluation} *)

(** Timestamps and durations, as [google.protobuf.Timestamp] and
    [google.protobuf.Duration] define them. *)
module Time : sig
  type span = Time.span = { seconds : int64; nanos : int }

  type timestamp = span
  (** Seconds since the Unix epoch, and nanoseconds in \[0, 1e9). *)

  type duration = span
  (** Seconds, and nanoseconds in (-1e9, 1e9) with the same sign. *)

  val parse_timestamp : string -> timestamp option
  (** RFC 3339, e.g. ["2009-02-13T23:31:30Z"] or ["2009-02-13T23:31:30.5+01:00"]. *)

  val timestamp_to_string : timestamp -> string
  val parse_duration : string -> duration option
  (** E.g. ["1h30m"], ["-1.5s"], ["100ms"], ["3ns"]. *)

  val duration_to_string : duration -> string
end

module Value = Value

module Descriptor = Descriptor
module Types = Types
module Message = Message

type eval_error = { message : string; loc : Position.loc }

type func = Value.t list -> (Value.t, string) result
(** An extension function. A receiver-style call [x.f(a, b)] passes
    [\[x; a; b\]], a global call [f(a, b)] passes [\[a; b\]]. Return
    [Error message] to raise a CEL runtime error. *)

val eval :
  ?vars:(string -> Value.t option) ->
  ?functions:(string * func) list ->
  ?container:string ->
  ?types:Types.t ->
  Ast.expr ->
  (Value.t, eval_error) result
(** Evaluate an expression.

    - [vars] binds variable names (possibly dotted, like ["a.b"]) to values;
      unbound names are an error. A dotted name in the expression resolves
      to the longest prefix that is bound, the rest being field selection.
    - [functions] adds functions, which take precedence over the standard
      ones of the same name. A name may be qualified, like ["math.greatest"].
    - [container] (e.g. ["a.b"]) is the namespace names are resolved in:
      [x] is looked up as ["a.b.x"], ["a.x"], then ["x"]; [.x] only as ["x"].
    - [types] are the protocol buffer message and enum types the expression
      may use: [pkg.Msg{f: 1}] builds a message, [m.f] reads a field, names
      such as [pkg.Msg] are type values and [pkg.Enum.VALUE] enum constants.
      The well-known types ([google.protobuf.Timestamp], wrappers, [Struct],
      ...) are always available. The [cel-proto] library loads [types] from
      [.proto] files.

    The error location is that of the sub-expression that failed. *)

val evaluate :
  ?max_depth:int ->
  ?vars:(string -> Value.t option) ->
  ?functions:(string * func) list ->
  ?container:string ->
  ?types:Types.t ->
  string ->
  (Value.t, error) result
(** Parse and evaluate; an evaluation error is reported at the start of the
    failing sub-expression, so {!format_error} works for both kinds. *)
