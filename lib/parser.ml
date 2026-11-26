(* A recursive-descent parser for the CEL grammar in cel-spec's
   doc/langdef.md:

     Expr           = ConditionalOr ["?" ConditionalOr ":" Expr] ;
     ConditionalOr  = [ConditionalOr "||"] ConditionalAnd ;
     ConditionalAnd = [ConditionalAnd "&&"] Relation ;
     Relation       = [Relation Relop] Addition ;
     Addition       = [Addition ("+" | "-")] Multiplication ;
     Multiplication = [Multiplication ("*" | "/" | "%")] Unary ;
     Unary          = Member | "!" {"!"} Member | "-" {"-"} Member ;
     Member         = Primary
                    | Member "." SELECTOR ["(" [ExprList] ")"]
                    | Member "[" Expr "]" ;
     Primary        = ["."] IDENT ["(" [ExprList] ")"]
                    | "(" Expr ")"
                    | "[" [ExprList] [","] "]"
                    | "{" [MapInits] [","] "}"
                    | ["."] SELECTOR { "." SELECTOR } "{" [FieldInits] [","] "}"
                    | LITERAL ;

   Left-recursive rules become loops. Message construction is parsed as a
   postfix "{" on a member that is a plain dotted name. *)

open Lexer

type error = { pos : Position.t; message : string }

exception Parse_error of int * string

type state = {
  toks : Lexer.t array;
  table : Position.table;
  mutable i : int;
  mutable last_stop : int;  (** end offset of the last consumed token *)
  mutable depth : int;
  max_depth : int;
}

let fail offset message = raise (Parse_error (offset, message))
let peek st = st.toks.(st.i).tok
let peek_at st k = st.toks.(min (st.i + k) (Array.length st.toks - 1)).tok
let current st = st.toks.(st.i)

let advance st =
  let t = current st in
  if t.tok <> EOF then st.i <- st.i + 1;
  st.last_stop <- t.stop;
  t

let loc st start stop : Position.loc =
  { start = Position.of_offset st.table start; stop = Position.of_offset st.table stop }

let mk st start desc : Ast.expr = { desc; loc = loc st start st.last_stop }

let unexpected st what =
  let t = current st in
  fail t.start (Printf.sprintf "expected %s but found %s" what (describe t.tok))

let expect st tok what =
  if peek st = tok then ignore (advance st) else unexpected st what

let optional_unsupported st =
  fail (current st).start "optional syntax ('.?', '[?', '{?') is not supported"

let keyword_name = function
  | TRUE -> Some "true"
  | FALSE -> Some "false"
  | NULL -> Some "null"
  | IN -> Some "in"
  | _ -> None

(* A field name after "." or in a message literal: any identifier, including
   reserved words, or a backquoted name; never a keyword. *)
let field_name st what =
  let t = current st in
  match t.tok with
  | IDENT s | QUOTED_IDENT s ->
      ignore (advance st);
      (s, loc st t.start t.stop)
  | tok -> (
      match keyword_name tok with
      | Some k ->
          fail t.start (Printf.sprintf "'%s' is a keyword and cannot be used as %s" k what)
      | None -> unexpected st what)

(* Signed integer literal from its unsigned magnitude. *)
let int_literal start ~negative m =
  let ok =
    if negative then Int64.unsigned_compare m Int64.min_int <= 0
    else Int64.unsigned_compare m Int64.max_int <= 0
  in
  if not ok then fail start "integer literal is out of range for a 64-bit signed integer";
  if negative then Int64.neg m else m

let rec parse_expr st =
  st.depth <- st.depth + 1;
  if st.depth > st.max_depth then
    fail (current st).start
      (Printf.sprintf "expression is nested too deeply (limit %d)" st.max_depth);
  let start = (current st).start in
  let cond = parse_or st in
  let e =
    if peek st = QUESTION then (
      ignore (advance st);
      let if_true = parse_or st in
      expect st COLON "':' in conditional expression";
      let if_false = parse_expr st in
      mk st start (Ast.Conditional { cond; if_true; if_false }))
    else cond
  in
  st.depth <- st.depth - 1;
  e

(* One left-associative binary level. *)
and binary_level st ops next =
  let start = (current st).start in
  let rec loop lhs =
    match List.assoc_opt (peek st) ops with
    | Some op ->
        ignore (advance st);
        let rhs = next st in
        loop (mk st start (Ast.Binary (op, lhs, rhs)))
    | None -> lhs
  in
  loop (next st)

and parse_or st = binary_level st [ (OR, Ast.Or) ] parse_and
and parse_and st = binary_level st [ (AND, Ast.And) ] parse_relation

and parse_relation st =
  binary_level st
    [
      (LT, Ast.Lt); (LE, Ast.Le); (GT, Ast.Gt); (GE, Ast.Ge); (EQ, Ast.Eq); (NE, Ast.Ne);
      (IN, Ast.In);
    ]
    parse_addition

and parse_addition st = binary_level st [ (PLUS, Ast.Add); (MINUS, Ast.Sub) ] parse_multiplication

and parse_multiplication st =
  binary_level st [ (STAR, Ast.Mul); (SLASH, Ast.Div); (PERCENT, Ast.Mod) ] parse_unary

(* Unary = "!" {"!"} Member | "-" {"-"} Member. The operators are kept one
   node each (cel-go drops pairs of them; we keep the tree faithful). A "-"
   directly before an int or double literal becomes the literal's sign. *)
and parse_unary st =
  let unary_run tok op =
    let rec collect acc = if peek st = tok then collect ((advance st).start :: acc) else acc in
    let starts = collect [] (* innermost operator first *) in
    let starts, operand =
      match (op, starts, peek st) with
      | Ast.Neg, last :: rest, (INT _ | DOUBLE _) -> (rest, parse_member st ~neg:(Some last))
      | _ -> (starts, parse_member st ~neg:None)
    in
    List.fold_left (fun e s -> mk st s (Ast.Unary (op, e))) operand starts
  in
  match peek st with
  | NOT -> unary_run NOT Ast.Not
  | MINUS -> unary_run MINUS Ast.Neg
  | _ -> parse_member st ~neg:None

and parse_args st =
  (* "(" already consumed *)
  if peek st = RPAREN then (
    ignore (advance st);
    [])
  else
    let rec loop acc =
      let e = parse_expr st in
      match peek st with
      | COMMA ->
          ignore (advance st);
          loop (e :: acc)
      | RPAREN ->
          ignore (advance st);
          List.rev (e :: acc)
      | _ -> unexpected st "',' or ')' in argument list"
    in
    loop []

(* [qualified] tracks whether the member so far is a plain dotted name
   ([a.b.c] or [.a.b.c]), which is what may precede "{" in a message
   literal. *)
and parse_member st ~neg =
  let start = match neg with Some s -> s | None -> (current st).start in
  let e, qualified = parse_primary st ~neg in
  let rec loop (e : Ast.expr) qualified =
    match peek st with
    | DOT ->
        ignore (advance st);
        if peek st = QUESTION then optional_unsupported st;
        let quoted = match peek st with QUOTED_IDENT _ -> true | _ -> false in
        let field, field_loc = field_name st "a field name" in
        if peek st = LPAREN && not quoted then (
          ignore (advance st);
          let args = parse_args st in
          loop (mk st start (Ast.Method_call { target = e; fn = field; fn_loc = field_loc; args })) None)
        else
          let qualified =
            match qualified with
            | Some (absolute, names) when not quoted -> Some (absolute, field :: names)
            | _ -> None
          in
          loop (mk st start (Ast.Select { operand = e; field; field_loc })) qualified
    | LBRACKET ->
        ignore (advance st);
        if peek st = QUESTION then optional_unsupported st;
        let index = parse_expr st in
        expect st RBRACKET "']'";
        loop (mk st start (Ast.Index { operand = e; index })) None
    | LBRACE -> (
        match qualified with
        | Some (absolute, rev_names) ->
            ignore (advance st);
            let fields = parse_field_inits st in
            loop
              (mk st start (Ast.Struct { absolute; type_name = List.rev rev_names; fields }))
              None
        | None ->
            fail (current st).start
              "'{' must follow a message type name such as 'a.b.Msg' to construct a message")
    | _ -> e
  in
  loop e qualified

and parse_field_inits st =
  (* "{" already consumed; FieldInits with an optional trailing ",". *)
  let rec loop acc =
    match peek st with
    | RBRACE ->
        ignore (advance st);
        List.rev acc
    | COMMA when acc = [] && peek_at st 1 = RBRACE ->
        ignore (advance st);
        ignore (advance st);
        []
    | QUESTION -> optional_unsupported st
    | _ -> (
        let field, field_loc = field_name st "a field name" in
        expect st COLON "':' after field name";
        let init = parse_expr st in
        let acc = { Ast.field; field_loc; init } :: acc in
        match peek st with
        | COMMA ->
            ignore (advance st);
            if peek st = RBRACE then (
              ignore (advance st);
              List.rev acc)
            else loop acc
        | RBRACE ->
            ignore (advance st);
            List.rev acc
        | _ -> unexpected st "',' or '}' in message literal")
  in
  loop []

(* A reserved word may still start a message type name, e.g. [as.Msg{}]:
   look ahead for ("." IDENT)* "{". *)
and starts_struct st =
  let rec go k =
    match (peek_at st k, peek_at st (k + 1)) with
    | DOT, IDENT _ -> go (k + 2)
    | LBRACE, _ -> true
    | _ -> false
  in
  go 1

and parse_primary st ~neg : Ast.expr * (bool * string list) option =
  let t = current st in
  let start = match neg with Some s -> s | None -> t.start in
  let name absolute =
    let t = current st in
    match t.tok with
    | IDENT s ->
        if peek_at st 1 = LPAREN then (
          if Lexer.is_reserved s then
            fail t.start (Printf.sprintf "'%s' is a reserved word and cannot be used as a function name" s);
          ignore (advance st);
          ignore (advance st);
          let args = parse_args st in
          (mk st start (Ast.Call { absolute; fn = s; args }), None))
        else (
          if Lexer.is_reserved s && not (starts_struct st) then
            fail t.start (Printf.sprintf "'%s' is a reserved word and cannot be used as an identifier" s);
          ignore (advance st);
          (mk st start (Ast.Ident { absolute; name = s }), Some (absolute, [ s ])))
    | QUOTED_IDENT _ -> fail t.start "backquoted names may only be used as field names"
    | tok -> (
        match keyword_name tok with
        | Some k when absolute ->
            fail t.start (Printf.sprintf "'%s' is a keyword and cannot be used as an identifier" k)
        | _ -> unexpected st "an identifier after '.'")
  in
  let const c =
    ignore (advance st);
    (mk st start (Ast.Const c), None)
  in
  match t.tok with
  | DOT ->
      ignore (advance st);
      name true
  | IDENT _ | QUOTED_IDENT _ -> name false
  | INT m -> const (Ast.Int (int_literal start ~negative:(neg <> None) m))
  | DOUBLE f -> const (Ast.Double (if neg <> None then -.f else f))
  | UINT u -> const (Ast.Uint u)
  | STRING s -> const (Ast.String s)
  | BYTES b -> const (Ast.Bytes b)
  | TRUE -> const (Ast.Bool true)
  | FALSE -> const (Ast.Bool false)
  | NULL -> const Ast.Null
  | LPAREN ->
      ignore (advance st);
      let e = parse_expr st in
      expect st RPAREN "')'";
      (e, None)
  | LBRACKET ->
      ignore (advance st);
      if peek st = QUESTION then optional_unsupported st;
      let elems = parse_list_elems st in
      (mk st start (Ast.List elems), None)
  | LBRACE ->
      ignore (advance st);
      let entries = parse_map_entries st in
      (mk st start (Ast.Map entries), None)
  | (NOT | MINUS) when st.i > 0 && (match st.toks.(st.i - 1).tok with NOT | MINUS -> true | _ -> false) ->
      fail t.start
        (Printf.sprintf "%s cannot directly follow another unary operator here; add parentheses"
           (describe t.tok))
  | _ -> unexpected st "an expression"

and parse_list_elems st =
  (* "[" already consumed: [ExprList] [","] "]" *)
  let rec loop acc =
    match peek st with
    | RBRACKET ->
        ignore (advance st);
        List.rev acc
    | COMMA when peek_at st 1 = RBRACKET ->
        ignore (advance st);
        ignore (advance st);
        List.rev acc
    | _ -> (
        let e = parse_expr st in
        match peek st with
        | COMMA ->
            ignore (advance st);
            if peek st = QUESTION then optional_unsupported st;
            if peek st = RBRACKET then (
              ignore (advance st);
              List.rev (e :: acc))
            else loop (e :: acc)
        | RBRACKET ->
            ignore (advance st);
            List.rev (e :: acc)
        | _ -> unexpected st "',' or ']' in list literal")
  in
  loop []

and parse_map_entries st =
  (* "{" already consumed: [MapInits] [","] "}" *)
  let rec loop acc =
    match peek st with
    | RBRACE ->
        ignore (advance st);
        List.rev acc
    | COMMA when acc = [] && peek_at st 1 = RBRACE ->
        ignore (advance st);
        ignore (advance st);
        []
    | QUESTION -> optional_unsupported st
    | _ -> (
        let start = (current st).start in
        let key = parse_expr st in
        expect st COLON "':' after map key";
        let value = parse_expr st in
        let acc = { Ast.key; value; entry_loc = loc st start st.last_stop } :: acc in
        match peek st with
        | COMMA ->
            ignore (advance st);
            if peek st = RBRACE then (
              ignore (advance st);
              List.rev acc)
            else loop acc
        | RBRACE ->
            ignore (advance st);
            List.rev acc
        | _ -> unexpected st "',' or '}' in map literal")
  in
  loop []

let default_max_depth = 250

let parse ?(max_depth = default_max_depth) source =
  let table = Position.table source in
  let error offset message = Error { pos = Position.of_offset table offset; message } in
  match Lexer.tokenize source with
  | exception Lexer.Lex_error (offset, message) -> error offset message
  | toks -> (
      let st = { toks; table; i = 0; last_stop = 0; depth = 0; max_depth } in
      match
        let e = parse_expr st in
        if peek st <> EOF then unexpected st "an operator or end of input";
        e
      with
      | e -> Ok e
      | exception Parse_error (offset, message) -> error offset message)
