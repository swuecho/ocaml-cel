(* The abstract syntax of CEL expressions. See ast.mli. *)

type loc = Position.loc

type constant =
  | Null
  | Bool of bool
  | Int of int64
  | Uint of int64
  | Double of float
  | String of string
  | Bytes of string

type unary_op = Not | Neg

type binary_op =
  | Or
  | And
  | Eq
  | Ne
  | Lt
  | Le
  | Gt
  | Ge
  | In
  | Add
  | Sub
  | Mul
  | Div
  | Mod

type expr = { desc : desc; loc : loc }

and desc =
  | Const of constant
  | Ident of { absolute : bool; name : string }
  | Select of { operand : expr; field : string; field_loc : loc }
  | Index of { operand : expr; index : expr }
  | Call of { absolute : bool; fn : string; args : expr list }
  | Method_call of { target : expr; fn : string; fn_loc : loc; args : expr list }
  | Unary of unary_op * expr
  | Binary of binary_op * expr * expr
  | Conditional of { cond : expr; if_true : expr; if_false : expr }
  | List of expr list
  | Map of map_entry list
  | Struct of {
      absolute : bool;
      type_name : string list;
      fields : field_init list;
    }

and map_entry = { key : expr; value : expr; entry_loc : loc }
and field_init = { field : string; field_loc : loc; init : expr }

let binary_op_symbol = function
  | Or -> "||"
  | And -> "&&"
  | Eq -> "=="
  | Ne -> "!="
  | Lt -> "<"
  | Le -> "<="
  | Gt -> ">"
  | Ge -> ">="
  | In -> "in"
  | Add -> "+"
  | Sub -> "-"
  | Mul -> "*"
  | Div -> "/"
  | Mod -> "%"

let unary_op_symbol = function Not -> "!" | Neg -> "-"

let equal_constant a b =
  match (a, b) with
  | Double x, Double y -> Int64.equal (Int64.bits_of_float x) (Int64.bits_of_float y)
  | _ -> a = b

let rec equal a b =
  match (a.desc, b.desc) with
  | Const x, Const y -> equal_constant x y
  | Ident x, Ident y -> x.absolute = y.absolute && String.equal x.name y.name
  | Select x, Select y -> String.equal x.field y.field && equal x.operand y.operand
  | Index x, Index y -> equal x.operand y.operand && equal x.index y.index
  | Call x, Call y ->
      x.absolute = y.absolute && String.equal x.fn y.fn && equal_list x.args y.args
  | Method_call x, Method_call y ->
      String.equal x.fn y.fn && equal x.target y.target && equal_list x.args y.args
  | Unary (o1, x), Unary (o2, y) -> o1 = o2 && equal x y
  | Binary (o1, x1, y1), Binary (o2, x2, y2) -> o1 = o2 && equal x1 x2 && equal y1 y2
  | Conditional x, Conditional y ->
      equal x.cond y.cond && equal x.if_true y.if_true && equal x.if_false y.if_false
  | List xs, List ys -> equal_list xs ys
  | Map xs, Map ys ->
      List.length xs = List.length ys
      && List.for_all2 (fun x y -> equal x.key y.key && equal x.value y.value) xs ys
  | Struct x, Struct y ->
      x.absolute = y.absolute
      && x.type_name = y.type_name
      && List.length x.fields = List.length y.fields
      && List.for_all2
           (fun a b -> String.equal a.field b.field && equal a.init b.init)
           x.fields y.fields
  | ( ( Const _ | Ident _ | Select _ | Index _ | Call _ | Method_call _ | Unary _
      | Binary _ | Conditional _ | List _ | Map _ | Struct _ ),
      _ ) ->
      false

and equal_list xs ys = List.length xs = List.length ys && List.for_all2 equal xs ys

(* S-expression dump, mainly for tests and debugging. *)

let sexp_of_constant = function
  | Null -> "null"
  | Bool b -> string_of_bool b
  | Int i -> Int64.to_string i
  | Uint u -> Printf.sprintf "%Luu" u
  | Double f -> Printf.sprintf "%h" f
  | String s -> Printf.sprintf "%S" s
  | Bytes s -> Printf.sprintf "b%S" s

let rec to_sexp e =
  let list xs = String.concat " " (List.map to_sexp xs) in
  let dot absolute = if absolute then "." else "" in
  match e.desc with
  | Const c -> sexp_of_constant c
  | Ident { absolute; name } -> dot absolute ^ name
  | Select { operand; field; _ } -> Printf.sprintf "(. %s %s)" (to_sexp operand) field
  | Index { operand; index } -> Printf.sprintf "([] %s %s)" (to_sexp operand) (to_sexp index)
  | Call { absolute; fn; args } ->
      Printf.sprintf "(call %s%s%s)" (dot absolute) fn
        (if args = [] then "" else " " ^ list args)
  | Method_call { target; fn; args; _ } ->
      Printf.sprintf "(method %s %s%s)" (to_sexp target) fn
        (if args = [] then "" else " " ^ list args)
  | Unary (op, x) -> Printf.sprintf "(%s %s)" (unary_op_symbol op) (to_sexp x)
  | Binary (op, x, y) ->
      Printf.sprintf "(%s %s %s)" (binary_op_symbol op) (to_sexp x) (to_sexp y)
  | Conditional { cond; if_true; if_false } ->
      Printf.sprintf "(?: %s %s %s)" (to_sexp cond) (to_sexp if_true) (to_sexp if_false)
  | List xs -> Printf.sprintf "(list%s)" (if xs = [] then "" else " " ^ list xs)
  | Map entries ->
      Printf.sprintf "(map%s)"
        (String.concat ""
           (List.map
              (fun { key; value; _ } ->
                Printf.sprintf " (%s %s)" (to_sexp key) (to_sexp value))
              entries))
  | Struct { absolute; type_name; fields } ->
      Printf.sprintf "(struct %s%s%s)" (dot absolute)
        (String.concat "." type_name)
        (String.concat ""
           (List.map
              (fun { field; init; _ } -> Printf.sprintf " (%s %s)" field (to_sexp init))
              fields))
