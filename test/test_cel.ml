let parse_ok src =
  match Cel.parse src with
  | Ok e -> e
  | Error err -> Alcotest.failf "parse of %S failed: %s" src (Cel.format_error ~source:src err)

let sexp src = Cel.Ast.to_sexp (parse_ok src)
let check_sexp (src, expected) = Alcotest.(check string) src expected (sexp src)
let cases name f xs = (name, `Quick, fun () -> List.iter f xs)

let contains s sub =
  let n = String.length sub in
  let rec go i = i + n <= String.length s && (String.sub s i n = sub || go (i + 1)) in
  go 0

(* Precedence and associativity *)

let precedence =
  [
    ("a + b * c", "(+ a (* b c))");
    ("a * b + c", "(+ (* a b) c)");
    ("a - b - c", "(- (- a b) c)");
    ("a / b * c % d", "(% (* (/ a b) c) d)");
    ("a + b < c * d", "(< (+ a b) (* c d))");
    ("a < b == c", "(== (< a b) c)");
    ("a in b == c in d", "(in (== (in a b) c) d)");
    ("a <= b >= c > d < e", "(< (> (>= (<= a b) c) d) e)");
    ("a || b && c", "(|| a (&& b c))");
    ("a && b || c", "(|| (&& a b) c)");
    ("a || b || c", "(|| (|| a b) c)");
    ("a && b && c", "(&& (&& a b) c)");
    ("a == b && c != d", "(&& (== a b) (!= c d))");
    ("a ? b : c ? d : e", "(?: a b (?: c d e))");
    ("a || b ? c && d : e", "(?: (|| a b) (&& c d) e)");
    ("(a ? b : c) ? d : e", "(?: (?: a b c) d e)");
    ("a ? (b ? c : d) : e", "(?: a (?: b c d) e)");
    ("!a && b", "(&& (! a) b)");
    ("!!a", "(! (! a))");
    ("-a * b", "(* (- a) b)");
    ("--a", "(- (- a))");
    ("-a.b", "(- (. a b))");
    ("!a.b()", "(! (method a b))");
    ("a.b[c].d(e)[f]", "([] (method ([] (. a b) c) d e) f)");
    ("a - -b", "(- a (- b))");
    ("a - -1", "(- a -1)");
    ("a-1", "(- a 1)");
    ("-1", "-1");
    ("--1", "(- -1)");
    ("-1u", "(- 1u)");
    ("-1.5", "-0x1.8p+0");
    ("-1.f()", "(method -1 f)");
    ("-(1)", "(- 1)");
    ("x in [1, 2] && y", "(&& (in x (list 1 2)) y)");
    ("a + b * c - d / e % f", "(- (+ a (* b c)) (% (/ d e) f))");
  ]

let structure =
  [
    ("a", "a");
    (".a", ".a");
    (".a.b", "(. .a b)");
    ("a.b.c", "(. (. a b) c)");
    ("f()", "(call f)");
    ("f(1, 2)", "(call f 1 2)");
    (".f(x)", "(call .f x)");
    ("a.f()", "(method a f)");
    ("a.b.f(x, y)", "(method (. a b) f x y)");
    ("[]", "(list)");
    ("[1, 2,]", "(list 1 2)");
    ("[,]", "(list)");
    ("{}", "(map)");
    ("{'a': 1, 2: b,}", "(map (\"a\" 1) (2 b))");
    ("{,}", "(map)");
    ("Msg{}", "(struct Msg)");
    ("a.b.Msg{f: 1, g: x}", "(struct a.b.Msg (f 1) (g x))");
    (".a.Msg{f: 1,}", "(struct .a.Msg (f 1))");
    ("Msg{f: 1}.f", "(. (struct Msg (f 1)) f)");
    ("Msg{as: 1, if: 2}", "(struct Msg (as 1) (if 2))");
    ("a.`b-c`", "(. a b-c)");
    ("a.`b c/d.e`", "(. a b c/d.e)");
    ("Msg{`f-g`: 1}", "(struct Msg (f-g 1))");
    ("a.as", "(. a as)");
    ("a.if()", "(method a if)");
    ("as.Msg{}", "(struct as.Msg)");
    ("has(a.b)", "(call has (. a b))");
    ("xs.all(x, x > 0)", "(method xs all x (> x 0))");
    ("[1, 2].map(x, x * 2)", "(method (list 1 2) map x (* x 2))");
    ("a // comment\n + b", "(+ a b)");
    ("a // comment at end", "a");
    (" \t\r\n\012a", "a");
    ( "deps[\"score_fraud\"].output.score < 90",
      "(< (. (. ([] deps \"score_fraud\") output) score) 90)" );
  ]

(* Literals and escapes *)

let const src =
  match (parse_ok src).desc with
  | Cel.Ast.Const c -> c
  | _ -> Alcotest.failf "%S is not a literal" src

let as_expr c = { Cel.Ast.desc = Const c; loc = Cel.Position.no_loc }

let constant =
  Alcotest.testable
    (fun ppf c -> Format.pp_print_string ppf (Cel.Ast.to_sexp (as_expr c)))
    (fun a b -> Cel.Ast.equal (as_expr a) (as_expr b))

let check_const (src, expected) = Alcotest.check constant src expected (const src)

let literals =
  let open Cel.Ast in
  [
    ("0", Int 0L);
    ("42", Int 42L);
    ("0x2A", Int 42L);
    ("0xff", Int 255L);
    ("-0x10", Int (-16L));
    ("9223372036854775807", Int Int64.max_int);
    ("-9223372036854775808", Int Int64.min_int);
    ("-0x8000000000000000", Int Int64.min_int);
    ("0u", Uint 0L);
    ("42U", Uint 42L);
    ("0x2Au", Uint 42L);
    ("18446744073709551615u", Uint (-1L));
    ("0xffffffffffffffffu", Uint (-1L));
    ("1.5", Double 1.5);
    (".5", Double 0.5);
    ("1e3", Double 1000.);
    ("1E+3", Double 1000.);
    ("2.5e-1", Double 0.25);
    ("-0.0", Double (-0.));
    ("-1e3", Double (-1000.));
    ("true", Bool true);
    ("false", Bool false);
    ("null", Null);
    ("'abc'", String "abc");
    ("\"abc\"", String "abc");
    ("''", String "");
    ("'''a'b''c'''", String "a'b''c");
    ("\"\"\"a\"b\nc\"\"\"", String "a\"b\nc");
    ("'''x''x'''", String "x''x");
    ("'\"\"'", String "\"\"");
    ("\"\\\"\"", String "\"");
    ("\"\\\\\"", String "\\");
    ("r\"\\\\\"", String "\\\\");
    ("R'\\n'", String "\\n");
    ("r'''a\\'''", String "a\\");
    ("'\\a\\b\\f\\n\\r\\t\\v\\?\\`\\'\\\"'", String "\007\b\012\n\r\t\011?`'\"");
    ("'\\x41\\X42'", String "AB");
    ("'\\101'", String "A");
    ("'\\377'", String "\xc3\xbf");
    ("'\\303\\277'", String "\xc3\x83\xc2\xbf");
    ("'\\xFF'", String "\xc3\xbf");
    ("'\\u00e9'", String "\xc3\xa9");
    ("'\\U0001F600'", String "\xf0\x9f\x98\x80");
    ("'h\xc3\xa9'", String "h\xc3\xa9");
    ("b'abc'", Bytes "abc");
    ("B\"abc\"", Bytes "abc");
    ("b'\xc3\xbf'", Bytes "\xc3\xbf");
    ("b'\\303\\277'", Bytes "\xc3\xbf");
    ("b'\\377'", Bytes "\xff");
    ("b'\\xff'", Bytes "\xff");
    ("b'''a\nb'''", Bytes "a\nb");
    ("br'\\x'", Bytes "\\x");
    ("bR\"\"\"\\u\"\"\"", Bytes "\\u");
    ("Br'a'", Bytes "a");
  ]

(* Errors carry positions *)

let check_error (src, line, column, needle) =
  match Cel.parse src with
  | Ok e -> Alcotest.failf "%S parsed as %s, expected an error" src (Cel.Ast.to_sexp e)
  | Error err ->
      let what = Printf.sprintf "%S -> %s" src (Cel.error_to_string err) in
      Alcotest.(check (pair int int)) what (line, column) (err.pos.line, err.pos.column);
      if not (contains err.message needle) then
        Alcotest.failf "%s: message does not mention %S" what needle

let errors =
  [
    ("", 1, 1, "found end of input");
    ("a +", 1, 4, "end of input");
    ("a + (b", 1, 7, "')'");
    ("a b", 1, 3, "identifier 'b'");
    ("f(a,)", 1, 5, "expected an expression");
    ("f(a b)", 1, 5, "argument list");
    ("[1 2]", 1, 4, "',' or ']'");
    ("{1: 2 3}", 1, 7, "',' or '}'");
    ("{1}", 1, 3, "':'");
    ("a ? b", 1, 6, "':'");
    ("a ? b ? c : d : e", 1, 7, "':'");
    ("a\n  && (b ||\n  )", 3, 3, "expected an expression");
    ("x = 1", 1, 3, "'=='");
    ("a & b", 1, 3, "'&&'");
    ("a | b", 1, 3, "'||'");
    ("a # b", 1, 3, "unexpected character '#'");
    ("'h\xc3\xa9' + \xe2\x82\xac", 1, 8, "unexpected character");
    ("'abc", 1, 1, "unterminated string");
    ("'ab\ncd'", 1, 1, "unterminated string");
    ("'ab\rcd'", 1, 1, "unterminated string");
    ("'''abc''", 1, 1, "unterminated string");
    ("r'abc", 1, 1, "unterminated string");
    ("x + b\"abc", 1, 5, "unterminated bytes");
    ("'\\s'", 1, 2, "invalid escape");
    ("'ab\\'", 1, 1, "unterminated");
    ("'\\x4'", 1, 2, "hexadecimal");
    ("'\\u12'", 1, 2, "escape");
    ("'\\uD83D'", 1, 2, "code point");
    ("'\\uD83D\\uDE03'", 1, 2, "code point");
    ("'\\U0000DE03'", 1, 2, "code point");
    ("'\\U00110000'", 1, 2, "code point");
    ("'\\400'", 1, 2, "octal");
    ("'\\12'", 1, 2, "octal");
    ("b'\\u0041'", 1, 3, "bytes");
    ("b'\\U00000041'", 1, 3, "bytes");
    ("9223372036854775808", 1, 1, "out of range");
    ("-9223372036854775809", 1, 1, "out of range");
    ("18446744073709551616u", 1, 1, "out of range");
    ("0x10000000000000000", 1, 1, "out of range");
    ("1e400", 1, 1, "out of range");
    ("12abc", 1, 1, "invalid number");
    ("0x", 1, 1, "invalid number");
    ("1e", 1, 1, "invalid number");
    ("1.5u", 1, 1, "invalid number");
    ("a.true", 1, 3, "keyword");
    ("Msg{null: 1}", 1, 5, "keyword");
    ("a.b(", 1, 5, "expected an expression");
    ("f(x){}", 1, 5, "message type name");
    ("(a.b){}", 1, 6, "message type name");
    ("a[0]{}", 1, 5, "message type name");
    ("a.`b`()", 1, 6, "operator or end of input");
    ("`a`", 1, 1, "field names");
    ("a.``", 1, 3, "empty quoted");
    ("a.`b", 1, 3, "unterminated quoted");
    ("!-a", 1, 2, "unary operator");
    ("-!a", 1, 2, "unary operator");
    ("a.?b", 1, 3, "optional syntax");
    ("a[?b]", 1, 3, "optional syntax");
    ("[?a]", 1, 2, "optional syntax");
    ("{?a: b}", 1, 2, "optional syntax");
    ("a)", 1, 2, "operator or end of input");
    ("\xff", 1, 1, "UTF-8");
    ("1 +\n\t\xc3\xa9x", 2, 2, "unexpected character '\xc3\xa9'");
  ]

let depth_limit () =
  let deep n = String.make n '(' ^ "1" ^ String.make n ')' in
  ignore (parse_ok (deep 200));
  (match Cel.parse (deep 300) with
  | Error { message; _ } -> Alcotest.(check bool) "mentions nesting" true (contains message "nested")
  | Ok _ -> Alcotest.fail "expected a depth error");
  match Cel.parse ~max_depth:10 (deep 20) with
  | Error _ -> ()
  | Ok _ -> Alcotest.fail "expected a depth error with max_depth:10"

let locations () =
  let src = "a.b +\n  f(c)" in
  let e = parse_ok src in
  let span (l : Cel.Position.loc) = (l.start.offset, l.stop.offset) in
  Alcotest.(check (pair int int)) "whole" (0, 12) (span e.loc);
  match e.desc with
  | Binary (_, l, r) -> (
      Alcotest.(check (pair int int)) "lhs" (0, 3) (span l.loc);
      Alcotest.(check (pair int int)) "rhs" (8, 12) (span r.loc);
      Alcotest.(check (pair int int))
        "rhs line:col" (2, 3)
        (r.loc.start.line, r.loc.start.column);
      match l.desc with
      | Select { field_loc; _ } -> Alcotest.(check (pair int int)) "field" (2, 3) (span field_loc)
      | _ -> Alcotest.fail "lhs is not a select")
  | _ -> Alcotest.fail "not a binary"

let format_error () =
  let src = "a &&\n\tb +" in
  match Cel.parse src with
  | Ok _ -> Alcotest.fail "expected error"
  | Error err ->
      Alcotest.(check string)
        "formatted" "2:5: expected an expression but found end of input\n | \tb +\n | \t   ^"
        (Cel.format_error ~source:src err)

(* Reserved words *)

let reserved_words =
  [
    "as"; "break"; "const"; "continue"; "else"; "for"; "function"; "if"; "import"; "let";
    "loop"; "package"; "namespace"; "return"; "var"; "void"; "while";
  ]

let rejected src =
  match Cel.parse src with
  | Error _ -> ()
  | Ok e -> Alcotest.failf "%S should be rejected, parsed as %s" src (Cel.Ast.to_sexp e)

let reserved () =
  List.iter
    (fun w ->
      check_error (w, 1, 1, "reserved word");
      check_error (w ^ " + 1", 1, 1, "reserved word");
      check_error (w ^ "(1)", 1, 1, "function name");
      check_error ("." ^ w, 1, 2, "reserved word");
      rejected ("x." ^ w ^ " && " ^ w);
      (* allowed as selectors, receiver functions and field names *)
      ignore (parse_ok ("a." ^ w));
      ignore (parse_ok ("a." ^ w ^ "()"));
      ignore (parse_ok ("Msg{" ^ w ^ ": 1}"));
      ignore (parse_ok (w ^ ".Msg{}")))
    reserved_words;
  List.iter
    (fun k ->
      List.iter rejected
        [ "a." ^ k; "a." ^ k ^ "()"; "Msg{" ^ k ^ ": 1}"; "." ^ k; k ^ "(1)"; k ^ ".Msg{}" ])
    [ "true"; "false"; "null"; "in" ]

(* Round trip: print and reparse *)

let round_trip src =
  let e = parse_ok src in
  let printed = Cel.to_string e in
  match Cel.parse printed with
  | Error err ->
      Alcotest.failf "%S printed as %S, which does not parse: %s" src printed
        (Cel.error_to_string err)
  | Ok e' ->
      if not (Cel.Ast.equal e e') then
        Alcotest.failf "%S printed as %S, which parses as %s instead of %s" src printed
          (Cel.Ast.to_sexp e') (Cel.Ast.to_sexp e);
      Alcotest.(check string) ("idempotent " ^ src) printed (Cel.to_string e')

let printed_forms =
  [
    ("a+b*c", "a + b * c");
    ("(a+b)*c", "(a + b) * c");
    ("a-(b-c)", "a - (b - c)");
    ("(a-b)-c", "a - b - c");
    ("a?b:(c?d:e)", "a ? b : c ? d : e");
    ("(a?b:c)?d:e", "(a ? b : c) ? d : e");
    ("-(1)", "-(1)");
    ("- -1", "-(-1)");
    ("!(-x)", "!(-x)");
    ("(-1).f", "(-1).f");
    ("1.0", "1.0");
    ("0.1", "0.1");
    ("1e100", "1e+100");
    ("0x10u", "16u");
    ("r'a\\b'", "\"a\\\\b\"");
    ("b'\\xff\\x00'", "b\"\\xff\\x00\"");
    ("'''a\nb'''", "\"a\\nb\"");
    ("{'a':1,}", "{\"a\": 1}");
    ("a . `b-c`", "a.`b-c`");
    (".x.Msg { f : 1 }", ".x.Msg{f: 1}");
  ]

let check_printed (src, expected) = Alcotest.(check string) src expected (Cel.to_string (parse_ok src))

let mk desc = { Cel.Ast.desc; loc = Cel.Position.no_loc }

let round_trip_ast () =
  (* Trees the parser does not produce from typical source still print in a
     form that reads back as the same tree. *)
  let open Cel.Ast in
  let one = mk (Const (Int 1L)) and minus_one = mk (Const (Int (-1L))) in
  let x = mk (Ident { absolute = false; name = "x" }) in
  let sel operand field = mk (Select { operand; field; field_loc = Cel.Position.no_loc }) in
  let cond c t f = mk (Conditional { cond = c; if_true = t; if_false = f }) in
  List.iter
    (fun e ->
      let printed = Cel.to_string e in
      match Cel.parse printed with
      | Ok e' when Cel.Ast.equal e e' -> ()
      | Ok e' -> Alcotest.failf "%s printed as %S reparses as %s" (to_sexp e) printed (to_sexp e')
      | Error err -> Alcotest.failf "%S: %s" printed (Cel.error_to_string err))
    [
      mk (Unary (Neg, one));
      mk (Unary (Neg, minus_one));
      mk (Unary (Neg, mk (Unary (Neg, one))));
      mk (Unary (Not, minus_one));
      mk (Unary (Not, mk (Unary (Neg, x))));
      mk (Unary (Neg, mk (Unary (Not, x))));
      sel minus_one "f";
      sel (mk (Unary (Neg, one))) "f";
      mk (Binary (Mul, minus_one, mk (Binary (Add, x, one))));
      mk (Binary (Sub, x, mk (Binary (Sub, x, one))));
      cond (cond x x x) (cond x x x) x;
      mk (Const (Double 1.0));
      mk (Const (Double 0.1));
      mk (Const (Double 1e100));
      mk (Const (Double (-0.0)));
      mk (Const (Double 5e-324));
      mk (Const (Double 1.7976931348623157e308));
      mk (Const (String "a\"b\\c\n\001\127\xc3\xa9"));
      mk (Const (Bytes "\000\255\"\\x"));
      sel x "a-b c";
      sel x "in";
    ]

let round_trip_sources =
  List.map fst precedence @ List.map fst structure @ List.map fst literals
  @ List.map fst printed_forms
  @ [
      "(a ? b : c) + 1";
      "f(a ? b : c, [x, y], {1: 2})";
      "-(a + b)";
      "!(a || b)";
      "(a + b).c";
      "(-x).y";
      "a.b.Msg{f: [1, 2], g: {\"k\": v}}.f[0]";
      "1.0 / 3.0 * 2.5e10 - .5";
      "x in {'a': 1} || !(y in [1])";
    ]

(* cel-spec conformance data. The tests/simple/testdata/*.textproto files are
   end-to-end tests, but every expression in them must parse, and the
   string/bytes literal tests in parse.textproto give the decoded value. *)

module Textproto = struct
  (* Just enough of protobuf text format to pull out string fields. *)
  type tok = Name of string | Str of string | Other

  let is_ident_char c =
    c = '_' || (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9')

  let is_hex c = (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f') || (c >= 'A' && c <= 'F')

  let unescape s =
    let b = Buffer.create (String.length s) in
    let n = String.length s in
    let hex j len = int_of_string ("0x" ^ String.sub s j len) in
    let rec go i =
      if i < n then
        if s.[i] <> '\\' then (
          Buffer.add_char b s.[i];
          go (i + 1))
        else
          let simple ch =
            Buffer.add_char b ch;
            go (i + 2)
          in
          match s.[i + 1] with
          | 'n' -> simple '\n'
          | 'r' -> simple '\r'
          | 't' -> simple '\t'
          | 'a' -> simple '\007'
          | 'b' -> simple '\b'
          | 'f' -> simple '\012'
          | 'v' -> simple '\011'
          | 'x' | 'X' ->
              let len = if i + 3 < n && is_hex s.[i + 3] then 2 else 1 in
              Buffer.add_char b (Char.chr (hex (i + 2) len));
              go (i + 2 + len)
          | 'u' ->
              Buffer.add_utf_8_uchar b (Uchar.of_int (hex (i + 2) 4));
              go (i + 6)
          | 'U' ->
              Buffer.add_utf_8_uchar b (Uchar.of_int (hex (i + 2) 8));
              go (i + 10)
          | '0' .. '7' ->
              let j = ref (i + 1) in
              while !j < n && !j < i + 4 && s.[!j] >= '0' && s.[!j] <= '7' do
                incr j
              done;
              Buffer.add_char b
                (Char.chr (int_of_string ("0o" ^ String.sub s (i + 1) (!j - i - 1))));
              go !j
          | c -> simple c
    in
    go 0;
    Buffer.contents b

  let tokenize src =
    let n = String.length src in
    let toks = ref [] in
    let rec go i =
      if i < n then
        match src.[i] with
        | '#' -> go (match String.index_from_opt src i '\n' with Some j -> j | None -> n)
        | ('"' | '\'') as q ->
            let j = ref (i + 1) in
            while src.[!j] <> q do
              if src.[!j] = '\\' then j := !j + 2 else incr j
            done;
            let s = unescape (String.sub src (i + 1) (!j - i - 1)) in
            (* adjacent strings concatenate *)
            (match !toks with
            | Str prev :: rest -> toks := Str (prev ^ s) :: rest
            | _ -> toks := Str s :: !toks);
            go (!j + 1)
        | c when is_ident_char c ->
            let j = ref i in
            while !j < n && (is_ident_char src.[!j] || src.[!j] = '.') do
              incr j
            done;
            toks := Name (String.sub src i (!j - i)) :: !toks;
            go !j
        | ' ' | '\t' | '\n' | '\r' | ':' -> go (i + 1)
        | _ ->
            toks := Other :: !toks;
            go (i + 1)
    in
    go 0;
    List.rev !toks

  type case = {
    file : string;
    name : string;
    expr : string;
    mutable value : [ `String of string | `Bytes of string ] option;
  }

  (* Each "expr" string starts a case, named after the latest "name"; a
     string_value/bytes_value after it, before the next test, belongs to it. *)
  let cases file =
    let src = In_channel.with_open_bin file In_channel.input_all in
    let set current v =
      Option.iter (fun c -> if c.value = None then c.value <- Some v) current
    in
    let rec go name current acc = function
      | Name "name" :: Str s :: rest -> go s current acc rest
      | Name "expr" :: Str s :: rest ->
          let c = { file = Filename.basename file; name; expr = s; value = None } in
          go name (Some c) (c :: acc) rest
      | Name "test" :: rest -> go name None acc rest
      | Name "string_value" :: Str s :: rest ->
          set current (`String s);
          go name current acc rest
      | Name "bytes_value" :: Str s :: rest ->
          set current (`Bytes s);
          go name current acc rest
      | _ :: rest -> go name current acc rest
      | [] -> List.rev acc
    in
    go "" None [] (tokenize src)
end

let conformance_files () =
  Sys.readdir "cel-spec" |> Array.to_list
  |> List.filter (fun f -> Filename.check_suffix f ".textproto")
  |> List.sort compare
  |> List.map (Filename.concat "cel-spec")

(* block_ext uses the optional-value syntax ('[?', '{?') in four
   expressions; that extension is not supported. *)
let uses_optional_syntax (c : Textproto.case) =
  c.file = "block_ext.textproto"
  &&
  match Cel.parse c.expr with
  | Error { message; _ } -> contains message "optional syntax"
  | Ok _ -> false

let literal_check (c : Textproto.case) =
  match ((parse_ok c.expr).desc, c.value) with
  | Const (String s), Some (`String v) -> Some (v, s)
  | Const (Bytes s), Some (`Bytes v) -> Some (v, s)
  | _ -> None

let conformance_file file =
  ( Filename.basename file,
    `Quick,
    fun () ->
      let cases = Textproto.cases file in
      if cases = [] then Alcotest.failf "no expressions found in %s" file;
      List.iter
        (fun (c : Textproto.case) ->
          if not (uses_optional_syntax c) then (
            (match Cel.parse c.expr with
            | Error err ->
                Alcotest.failf "%s/%s: %S:\n%s" c.file c.name c.expr
                  (Cel.format_error ~source:c.expr err)
            | Ok _ -> ());
            round_trip c.expr;
            if c.file = "parse.textproto" then
              Option.iter
                (fun (expected, got) ->
                  Alcotest.(check string) (c.name ^ " " ^ c.expr) expected got)
                (literal_check c)))
        cases )

let literal_values_checked () =
  (* Make sure the literal value checks really ran. *)
  let cases = Textproto.cases "cel-spec/parse.textproto" in
  let n = List.length (List.filter_map literal_check cases) in
  if n < 100 then Alcotest.failf "only %d literal value checks in parse.textproto" n

let () =
  Alcotest.run "cel"
    [
      ( "parse",
        [
          cases "precedence and associativity" check_sexp precedence;
          cases "structure" check_sexp structure;
          ("locations", `Quick, locations);
          ("depth limit", `Quick, depth_limit);
        ] );
      ("literals", [ cases "literals and escapes" check_const literals ]);
      ( "errors",
        [
          cases "positions and messages" check_error errors; ("format_error", `Quick, format_error);
        ] );
      ("reserved", [ ("reserved words and keywords", `Quick, reserved) ]);
      ( "printer",
        [
          cases "printed forms" check_printed printed_forms;
          cases "round trip sources" round_trip round_trip_sources;
          ("round trip trees", `Quick, round_trip_ast);
        ] );
      ( "cel-spec",
        ("parse.textproto literal values", `Quick, literal_values_checked)
        :: List.map conformance_file (conformance_files ()) );
    ]
