(** The abstract syntax of CEL expressions.

    Every node carries the source span it was parsed from. The tree mirrors
    the CEL grammar closely; nothing is desugared. In particular, macros such
    as [has(m.f)] or [xs.all(x, p)] are ordinary {!Call} / {!Method_call}
    nodes: expanding them is left to a later stage. *)

type loc = Position.loc

type constant =
  | Null
  | Bool of bool
  | Int of int64  (** A signed 64-bit integer. *)
  | Uint of int64
      (** An unsigned 64-bit integer, stored in the bits of an [int64]: use
          [Int64.unsigned_*] functions or [Printf "%Lu"] to read it. *)
  | Double of float
  | String of string  (** Decoded text, as valid UTF-8. *)
  | Bytes of string  (** Decoded octets. *)

type unary_op =
  | Not  (** [!] *)
  | Neg  (** [-] *)

type binary_op =
  | Or  (** [||] *)
  | And  (** [&&] *)
  | Eq  (** [==] *)
  | Ne  (** [!=] *)
  | Lt  (** [<] *)
  | Le  (** [<=] *)
  | Gt  (** [>] *)
  | Ge  (** [>=] *)
  | In  (** [in] *)
  | Add  (** [+] *)
  | Sub  (** [-] *)
  | Mul  (** [*] *)
  | Div  (** [/] *)
  | Mod  (** [%] *)

type expr = { desc : desc; loc : loc }

and desc =
  | Const of constant
      (** A literal. A [-] written directly before an int or double literal
          is folded into it (so [-9223372036854775808] is representable), as
          cel-go does; [-x] and [-1u] stay {!Unary}. *)
  | Ident of { absolute : bool; name : string }
      (** [name], or [.name] when [absolute] (resolved in the root scope). *)
  | Select of { operand : expr; field : string; field_loc : loc }
      (** [operand.field]. A dotted name such as [a.b.c] is a chain of
          selects over an {!Ident}; name resolution decides later whether it
          is a qualified name or field access. *)
  | Index of { operand : expr; index : expr }  (** [operand\[index\]] *)
  | Call of { absolute : bool; fn : string; args : expr list }
      (** A global call [fn(args)] or [.fn(args)]. *)
  | Method_call of { target : expr; fn : string; fn_loc : loc; args : expr list }
      (** A receiver-style call [target.fn(args)]. *)
  | Unary of unary_op * expr
  | Binary of binary_op * expr * expr
  | Conditional of { cond : expr; if_true : expr; if_false : expr }
      (** [cond ? if_true : if_false] *)
  | List of expr list  (** [\[a, b\]] *)
  | Map of map_entry list  (** [{k: v, ...}] *)
  | Struct of { absolute : bool; type_name : string list; fields : field_init list }
      (** Message construction [a.b.C{field: x}]; [type_name] is
          [\["a"; "b"; "C"\]]. *)

and map_entry = { key : expr; value : expr; entry_loc : loc }
and field_init = { field : string; field_loc : loc; init : expr }

val binary_op_symbol : binary_op -> string
val unary_op_symbol : unary_op -> string

val equal : expr -> expr -> bool
(** Structural equality that ignores source locations. Doubles are compared
    bit for bit, so [-0.0] and [0.0] differ. *)

val to_sexp : expr -> string
(** A compact, fully parenthesized dump, e.g. [(+ a ( * b c))]. Meant for
    tests and debugging; the format is not stable. *)
