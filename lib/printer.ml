(* Printing an AST back to CEL source, with as few parentheses as the
   grammar allows. [Parser.parse (to_string e)] gives back [e] (up to
   locations and the spelling of literals). *)

open Ast

(* Precedence levels, loosest first, as in the langdef table. *)
let p_cond = 1
let p_or = 2
let p_and = 3
let p_rel = 4
let p_add = 5
let p_mul = 6
let p_unary = 7
let p_member = 8

let binary_prec = function
  | Or -> p_or
  | And -> p_and
  | Eq | Ne | Lt | Le | Gt | Ge | In -> p_rel
  | Add | Sub -> p_add
  | Mul | Div | Mod -> p_mul

let is_negative_number = function
  | Const (Int i) -> Int64.compare i 0L < 0
  | Const (Double f) -> Float.sign_bit f
  | _ -> false

let prec e =
  match e.desc with
  | Conditional _ -> p_cond
  | Binary (op, _, _) -> binary_prec op
  | Unary _ -> p_unary
  | d when is_negative_number d -> p_unary
  | _ -> p_member

let keywords = [ "true"; "false"; "null"; "in" ]

let is_selector s =
  s <> ""
  && Lexer.is_ident_start s.[0]
  && String.for_all Lexer.is_ident_char s
  && not (List.mem s keywords)

let field_name s = if is_selector s then s else "`" ^ s ^ "`"

let double_to_string f =
  let rec shortest p =
    let s = Printf.sprintf "%.*g" p f in
    if p >= 17 || float_of_string s = f then s else shortest (p + 1)
  in
  let s = shortest 15 in
  if String.exists (fun c -> c = '.' || c = 'e' || c = 'n' || c = 'i') s then s
  else s ^ ".0"

let escape_string ~bytes s =
  let b = Buffer.create (String.length s + 2) in
  Buffer.add_char b '"';
  String.iter
    (fun c ->
      match c with
      | '"' -> Buffer.add_string b "\\\""
      | '\\' -> Buffer.add_string b "\\\\"
      | '\n' -> Buffer.add_string b "\\n"
      | '\r' -> Buffer.add_string b "\\r"
      | '\t' -> Buffer.add_string b "\\t"
      | c when Char.code c < 0x20 || Char.code c = 0x7f ->
          Printf.bprintf b "\\x%02x" (Char.code c)
      | c when bytes && Char.code c >= 0x80 -> Printf.bprintf b "\\x%02x" (Char.code c)
      | c -> Buffer.add_char b c (* strings are valid UTF-8 *))
    s;
  Buffer.add_char b '"';
  Buffer.contents b

let constant_to_string = function
  | Null -> "null"
  | Bool b -> string_of_bool b
  | Int i -> Int64.to_string i
  | Uint u -> Printf.sprintf "%Luu" u
  | Double f -> double_to_string f
  | String s -> escape_string ~bytes:false s
  | Bytes s -> "b" ^ escape_string ~bytes:true s

let rec print b ~min e =
  let paren = prec e < min in
  if paren then Buffer.add_char b '(';
  (match e.desc with
  | Const c -> Buffer.add_string b (constant_to_string c)
  | Ident { absolute; name } ->
      if absolute then Buffer.add_char b '.';
      Buffer.add_string b name
  | Select { operand; field; _ } ->
      print b ~min:p_member operand;
      Buffer.add_char b '.';
      Buffer.add_string b (field_name field)
  | Index { operand; index } ->
      print b ~min:p_member operand;
      Buffer.add_char b '[';
      print b ~min:0 index;
      Buffer.add_char b ']'
  | Call { absolute; fn; args } ->
      if absolute then Buffer.add_char b '.';
      Buffer.add_string b fn;
      print_args b args
  | Method_call { target; fn; args; _ } ->
      print b ~min:p_member target;
      Buffer.add_char b '.';
      Buffer.add_string b fn;
      print_args b args
  | Unary (op, x) -> (
      Buffer.add_string b (unary_op_symbol op);
      match x.desc with
      | Unary (op', _) when op' = op -> print b ~min:p_unary x
      | Const (Int _ | Double _) when op = Neg ->
          (* "-1" would read back as the literal -1, not a negation. *)
          Buffer.add_char b '(';
          print b ~min:0 x;
          Buffer.add_char b ')'
      | _ -> print b ~min:p_member x)
  | Binary (op, l, r) ->
      let p = binary_prec op in
      print b ~min:p l;
      Buffer.add_string b (" " ^ binary_op_symbol op ^ " ");
      print b ~min:(p + 1) r
  | Conditional { cond; if_true; if_false } ->
      print b ~min:p_or cond;
      Buffer.add_string b " ? ";
      print b ~min:p_or if_true;
      Buffer.add_string b " : ";
      print b ~min:p_cond if_false
  | List xs ->
      Buffer.add_char b '[';
      sep b (print b ~min:0) xs;
      Buffer.add_char b ']'
  | Map entries ->
      Buffer.add_char b '{';
      sep b
        (fun { key; value; _ } ->
          print b ~min:0 key;
          Buffer.add_string b ": ";
          print b ~min:0 value)
        entries;
      Buffer.add_char b '}'
  | Struct { absolute; type_name; fields } ->
      if absolute then Buffer.add_char b '.';
      Buffer.add_string b (String.concat "." type_name);
      Buffer.add_char b '{';
      sep b
        (fun { field; init; _ } ->
          Buffer.add_string b (field_name field);
          Buffer.add_string b ": ";
          print b ~min:0 init)
        fields;
      Buffer.add_char b '}');
  if paren then Buffer.add_char b ')'

and print_args b args =
  Buffer.add_char b '(';
  sep b (print b ~min:0) args;
  Buffer.add_char b ')'

and sep : 'a. Buffer.t -> ('a -> unit) -> 'a list -> unit =
 fun b f xs ->
  List.iteri
    (fun i x ->
      if i > 0 then Buffer.add_string b ", ";
      f x)
    xs

let to_string e =
  let b = Buffer.create 64 in
  print b ~min:0 e;
  Buffer.contents b
