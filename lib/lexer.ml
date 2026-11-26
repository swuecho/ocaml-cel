(* A hand-written lexer for CEL, following the lexis in cel-spec's
   doc/langdef.md. The whole input is turned into an array of tokens up
   front, which gives the parser cheap lookahead. *)

type token =
  | LPAREN
  | RPAREN
  | LBRACKET
  | RBRACKET
  | LBRACE
  | RBRACE
  | DOT
  | COMMA
  | COLON
  | QUESTION
  | NOT
  | MINUS
  | PLUS
  | STAR
  | SLASH
  | PERCENT
  | EQ
  | NE
  | LT
  | LE
  | GT
  | GE
  | AND
  | OR
  | IN
  | TRUE
  | FALSE
  | NULL
  | IDENT of string
  | QUOTED_IDENT of string  (** [`name`], allowed only as a field name *)
  | INT of int64  (** magnitude, as unsigned bits; the sign is the parser's *)
  | UINT of int64
  | DOUBLE of float
  | STRING of string
  | BYTES of string
  | EOF

type t = { tok : token; start : int; stop : int }

exception Lex_error of int * string

let describe = function
  | LPAREN -> "'('"
  | RPAREN -> "')'"
  | LBRACKET -> "'['"
  | RBRACKET -> "']'"
  | LBRACE -> "'{'"
  | RBRACE -> "'}'"
  | DOT -> "'.'"
  | COMMA -> "','"
  | COLON -> "':'"
  | QUESTION -> "'?'"
  | NOT -> "'!'"
  | MINUS -> "'-'"
  | PLUS -> "'+'"
  | STAR -> "'*'"
  | SLASH -> "'/'"
  | PERCENT -> "'%'"
  | EQ -> "'=='"
  | NE -> "'!='"
  | LT -> "'<'"
  | LE -> "'<='"
  | GT -> "'>'"
  | GE -> "'>='"
  | AND -> "'&&'"
  | OR -> "'||'"
  | IN -> "'in'"
  | TRUE -> "'true'"
  | FALSE -> "'false'"
  | NULL -> "'null'"
  | IDENT s -> Printf.sprintf "identifier '%s'" s
  | QUOTED_IDENT s -> Printf.sprintf "quoted identifier `%s`" s
  | INT _ -> "integer literal"
  | UINT _ -> "unsigned integer literal"
  | DOUBLE _ -> "double literal"
  | STRING _ -> "string literal"
  | BYTES _ -> "bytes literal"
  | EOF -> "end of input"

let is_digit c = c >= '0' && c <= '9'
let is_hex c = is_digit c || (c >= 'a' && c <= 'f') || (c >= 'A' && c <= 'F')
let is_ident_start c = c = '_' || (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z')
let is_ident_char c = is_ident_start c || is_digit c

let is_quoted_ident_char c =
  is_ident_char c || c = '.' || c = '-' || c = '/' || c = ' '

let hex_value c =
  match c with
  | '0' .. '9' -> Char.code c - 48
  | 'a' .. 'f' -> Char.code c - 87
  | 'A' .. 'F' -> Char.code c - 55
  | _ -> invalid_arg "hex_value"

(* The source must be UTF-8; report the first offending byte. *)
let check_utf8 s =
  let n = String.length s in
  let rec go i =
    if i < n then
      let d = String.get_utf_8_uchar s i in
      if Uchar.utf_decode_is_valid d then go (i + Uchar.utf_decode_length d)
      else raise (Lex_error (i, "invalid UTF-8 in input"))
  in
  go 0

let is_surrogate cp = cp >= 0xD800 && cp <= 0xDFFF

(* String and bytes literals. [start] is the offset of the first character of
   the token (including any [b]/[r] prefix), [q] the offset of the opening
   quote. Returns the decoded contents and the offset just past the token. *)
let lex_quoted src ~start ~q ~raw ~bytes =
  let n = String.length src in
  let quote = src.[q] in
  let triple = q + 2 < n && src.[q + 1] = quote && src.[q + 2] = quote in
  let buf = Buffer.create 16 in
  let add_code_point at cp =
    if bytes then Buffer.add_char buf (Char.chr cp)
    else if is_surrogate cp || cp > 0x10FFFF then
      raise (Lex_error (at, Printf.sprintf "invalid Unicode code point U+%04X" cp))
    else Buffer.add_utf_8_uchar buf (Uchar.of_int cp)
  in
  let hex_escape at i digits =
    if i + digits > n then raise (Lex_error (at, "incomplete escape sequence"));
    let v = ref 0 in
    for k = i to i + digits - 1 do
      if not (is_hex src.[k]) then
        raise (Lex_error (at, "invalid hexadecimal digit in escape sequence"));
      v := (!v * 16) + hex_value src.[k]
    done;
    !v
  in
  (* Decode the escape whose backslash is at [at]; return the next offset. *)
  let escape at =
    if at + 1 >= n then raise (Lex_error (at, "incomplete escape sequence"));
    let c = src.[at + 1] in
    let simple ch =
      Buffer.add_char buf ch;
      at + 2
    in
    match c with
    | 'a' -> simple '\007'
    | 'b' -> simple '\b'
    | 'f' -> simple '\012'
    | 'n' -> simple '\n'
    | 'r' -> simple '\r'
    | 't' -> simple '\t'
    | 'v' -> simple '\011'
    | '\\' | '?' | '"' | '\'' | '`' -> simple c
    | 'x' | 'X' ->
        add_code_point at (hex_escape at (at + 2) 2);
        at + 4
    | 'u' | 'U' ->
        if bytes then
          raise
            (Lex_error (at, Printf.sprintf "\\%c escapes are not allowed in bytes literals" c));
        let digits = if c = 'u' then 4 else 8 in
        add_code_point at (hex_escape at (at + 2) digits);
        at + 2 + digits
    | '0' .. '3' ->
        if
          at + 3 < n
          && src.[at + 2] >= '0'
          && src.[at + 2] <= '7'
          && src.[at + 3] >= '0'
          && src.[at + 3] <= '7'
        then (
          add_code_point at
            (((Char.code c - 48) * 64)
            + ((Char.code src.[at + 2] - 48) * 8)
            + (Char.code src.[at + 3] - 48));
          at + 4)
        else raise (Lex_error (at, "octal escapes need exactly three digits (\\000 to \\377)"))
    | '4' .. '7' -> raise (Lex_error (at, "octal escapes must be in the range \\000 to \\377"))
    | _ -> raise (Lex_error (at, Printf.sprintf "invalid escape sequence '\\%c'" c))
  in
  let unterminated () =
    raise
      (Lex_error
         ( start,
           if bytes then "unterminated bytes literal" else "unterminated string literal" ))
  in
  let rec single i =
    if i >= n then unterminated ()
    else
      let c = src.[i] in
      if c = quote then i + 1
      else if c = '\n' || c = '\r' then unterminated ()
      else if c = '\\' && not raw then single (escape i)
      else (
        Buffer.add_char buf c;
        single (i + 1))
  in
  let rec multi i =
    if i >= n then unterminated ()
    else if i + 2 < n && src.[i] = quote && src.[i + 1] = quote && src.[i + 2] = quote
    then i + 3
    else if src.[i] = '\\' && not raw then multi (escape i)
    else (
      Buffer.add_char buf src.[i];
      multi (i + 1))
  in
  let stop = if triple then multi (q + 3) else single (q + 1) in
  (Buffer.contents buf, stop)

(* Numbers: INT_LIT, UINT_LIT and FLOAT_LIT, without their sign. *)
let lex_number src start =
  let n = String.length src in
  let digits_from i pred =
    let j = ref i in
    while !j < n && pred src.[!j] do
      incr j
    done;
    !j
  in
  let bad i = raise (Lex_error (start, Printf.sprintf "invalid number literal '%s'" (String.sub src start (i - start)))) in
  let finish i tok =
    (* A number running straight into a name, e.g. [1a] or [0x], is an error
       rather than two tokens. *)
    if i < n && is_ident_char src.[i] then bad (digits_from i is_ident_char)
    else (tok, i)
  in
  let unsigned_of text i =
    match Int64.of_string_opt text with
    | Some v -> v
    | None ->
        raise
          (Lex_error
             ( start,
               Printf.sprintf "integer literal '%s' is out of range"
                 (String.sub src start (i - start)) ))
  in
  let int_or_uint text i =
    if i < n && (src.[i] = 'u' || src.[i] = 'U') then
      finish (i + 1) (UINT (unsigned_of text i))
    else finish i (INT (unsigned_of text i))
  in
  if
    start + 1 < n
    && src.[start] = '0'
    && src.[start + 1] = 'x'
  then
    let j = digits_from (start + 2) is_hex in
    if j = start + 2 then bad (digits_from j is_ident_char)
    else int_or_uint ("0x" ^ String.sub src (start + 2) (j - start - 2)) j
  else
    let j = digits_from start is_digit in
    let j, frac =
      if j + 1 < n && src.[j] = '.' && is_digit src.[j + 1] then
        (digits_from (j + 1) is_digit, true)
      else (j, false)
    in
    let j, exp =
      if j < n && (src.[j] = 'e' || src.[j] = 'E') then
        let k = if j + 1 < n && (src.[j + 1] = '+' || src.[j + 1] = '-') then j + 2 else j + 1 in
        if k < n && is_digit src.[k] then (digits_from k is_digit, true)
        else bad (digits_from k is_ident_char)
      else (j, false)
    in
    if frac || exp then (
      let text = String.sub src start (j - start) in
      let f = float_of_string text in
      if Float.is_finite f then finish j (DOUBLE f)
      else raise (Lex_error (start, Printf.sprintf "double literal '%s' is out of range" text)))
    else
      (* Decimal: "0u" makes OCaml read the digits as an unsigned 64-bit
         value, failing on overflow. *)
      int_or_uint ("0u" ^ String.sub src start (j - start)) j

let tokenize src =
  check_utf8 src;
  let n = String.length src in
  let toks = ref [] in
  let emit tok start stop = toks := { tok; start; stop } :: !toks in
  let rec go i =
    if i >= n then emit EOF n n
    else
      let c = src.[i] in
      let next = if i + 1 < n then src.[i + 1] else '\000' in
      let op tok len =
        emit tok i (i + len);
        go (i + len)
      in
      match c with
      | ' ' | '\t' | '\n' | '\r' | '\012' -> go (i + 1)
      | '/' when next = '/' ->
          let j = match String.index_from_opt src i '\n' with Some j -> j | None -> n in
          go j
      | '(' -> op LPAREN 1
      | ')' -> op RPAREN 1
      | '[' -> op LBRACKET 1
      | ']' -> op RBRACKET 1
      | '{' -> op LBRACE 1
      | '}' -> op RBRACE 1
      | ',' -> op COMMA 1
      | ':' -> op COLON 1
      | '?' -> op QUESTION 1
      | '+' -> op PLUS 1
      | '-' -> op MINUS 1
      | '*' -> op STAR 1
      | '/' -> op SLASH 1
      | '%' -> op PERCENT 1
      | '=' when next = '=' -> op EQ 2
      | '=' -> raise (Lex_error (i, "unexpected '=' (did you mean '=='?)"))
      | '!' when next = '=' -> op NE 2
      | '!' -> op NOT 1
      | '<' when next = '=' -> op LE 2
      | '<' -> op LT 1
      | '>' when next = '=' -> op GE 2
      | '>' -> op GT 1
      | '&' when next = '&' -> op AND 2
      | '&' -> raise (Lex_error (i, "unexpected '&' (did you mean '&&'?)"))
      | '|' when next = '|' -> op OR 2
      | '|' -> raise (Lex_error (i, "unexpected '|' (did you mean '||'?)"))
      | '.' when is_digit next -> number i
      | '.' -> op DOT 1
      | '0' .. '9' -> number i
      | '"' | '\'' ->
          let s, j = lex_quoted src ~start:i ~q:i ~raw:false ~bytes:false in
          emit (STRING s) i j;
          go j
      | ('b' | 'B') when next = '"' || next = '\'' ->
          let s, j = lex_quoted src ~start:i ~q:(i + 1) ~raw:false ~bytes:true in
          emit (BYTES s) i j;
          go j
      | ('b' | 'B')
        when (next = 'r' || next = 'R')
             && i + 2 < n
             && (src.[i + 2] = '"' || src.[i + 2] = '\'') ->
          let s, j = lex_quoted src ~start:i ~q:(i + 2) ~raw:true ~bytes:true in
          emit (BYTES s) i j;
          go j
      | ('r' | 'R') when next = '"' || next = '\'' ->
          let s, j = lex_quoted src ~start:i ~q:(i + 1) ~raw:true ~bytes:false in
          emit (STRING s) i j;
          go j
      | '`' ->
          let j = ref (i + 1) in
          while !j < n && is_quoted_ident_char src.[!j] do
            incr j
          done;
          if !j >= n || src.[!j] <> '`' then
            raise
              (Lex_error
                 ( i,
                   "unterminated quoted identifier (only letters, digits, '_', '.', \
                    '-', '/' and spaces may appear between backquotes)" ))
          else if !j = i + 1 then raise (Lex_error (i, "empty quoted identifier"))
          else (
            emit (QUOTED_IDENT (String.sub src (i + 1) (!j - i - 1))) i (!j + 1);
            go (!j + 1))
      | c when is_ident_start c ->
          let j = ref (i + 1) in
          while !j < n && is_ident_char src.[!j] do
            incr j
          done;
          let tok =
            match String.sub src i (!j - i) with
            | "true" -> TRUE
            | "false" -> FALSE
            | "null" -> NULL
            | "in" -> IN
            | s -> IDENT s
          in
          emit tok i !j;
          go !j
      | _ ->
          let d = String.get_utf_8_uchar src i in
          let len = Uchar.utf_decode_length d in
          raise (Lex_error (i, Printf.sprintf "unexpected character '%s'" (String.sub src i len)))
  and number i =
    let tok, j = lex_number src i in
    emit tok i j;
    go j
  in
  go 0;
  Array.of_list (List.rev !toks)

(* Words that cannot be used as identifiers or global function names, though
   they may be used as field names and receiver-style function names. *)
let reserved =
  [
    "as"; "break"; "const"; "continue"; "else"; "for"; "function"; "if"; "import";
    "let"; "loop"; "package"; "namespace"; "return"; "var"; "void"; "while";
  ]

let is_reserved s = List.mem s reserved
