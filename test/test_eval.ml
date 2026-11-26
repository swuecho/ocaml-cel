module V = Cel.Value

let value = Alcotest.testable V.pp (fun a b -> V.type_name a = V.type_name b && V.equal a b)

let eval ?vars ?functions ?container src =
  match Cel.evaluate ?vars ?functions ?container src with
  | Ok v -> v
  | Error e -> Alcotest.failf "%S failed:\n%s" src (Cel.format_error ~source:src e)

let check ?vars ?functions ?container (src, expected) =
  Alcotest.check value src expected (eval ?vars ?functions ?container src)

let check_error ?vars ?functions ?container (src, (line, column), needle) =
  match Cel.evaluate ?vars ?functions ?container src with
  | Ok v -> Alcotest.failf "%S gave %s, expected an error" src (V.to_string v)
  | Error e ->
      let what = Printf.sprintf "%S -> %s" src (Cel.error_to_string e) in
      Alcotest.(check (pair int int)) what (line, column) (e.pos.line, e.pos.column);
      let n = String.length needle in
      let rec has i = i + n <= String.length e.message && (String.sub e.message i n = needle || has (i + 1)) in
      if not (has 0) then Alcotest.failf "%s: message does not mention %S" what needle

let cases name f xs = (name, `Quick, fun () -> List.iter f xs)

(* errand's use case: task outputs as JSON, a stored condition over them. *)
let deps =
  V.of_json
    (`Assoc
      [
        ("score_fraud", `Assoc [ ("output", `Assoc [ ("score", `Int 42); ("flags", `List [ `String "new_device" ]) ]) ]);
        ("lookup", `Assoc [ ("output", `Assoc [ ("ratio", `Float 0.25); ("country", `String "NZ"); ("note", `Null) ]) ]);
      ])

let vars = function
  | "deps" -> Some deps
  | "now" -> Some (V.Timestamp (Option.get (Cel.Time.parse_timestamp "2026-11-21T09:30:00Z")))
  | "a.b" -> Some (V.map [ (V.String "c", V.Int 1L) ])
  | "a" -> Some (V.map [ (V.String "b", V.map [ (V.String "c", V.Int 2L) ]) ])
  | "x" -> Some (V.Int 10L)
  | _ -> None

let json_cases =
  [
    ({|deps["score_fraud"].output.score < 90|}, V.Bool true);
    ("deps.score_fraud.output.score >= 42 && deps.lookup.output.ratio < 0.5", V.Bool true);
    ("deps.lookup.output.ratio == 1 / 4", V.Bool false (* int division: 0 *));
    ("deps.lookup.output.ratio == 1.0 / 4.0", V.Bool true);
    ("deps.score_fraud.output.score == 42.0", V.Bool true);
    ("'new_device' in deps.score_fraud.output.flags", V.Bool true);
    ("has(deps.lookup.output.note) && deps.lookup.output.note == null", V.Bool true);
    ("has(deps.lookup.output.missing)", V.Bool false);
    ("deps.lookup.output.country in ['NZ', 'AU'] ? 'anz' : 'other'", V.String "anz");
    ("deps.all(k, has(deps[k].output))", V.Bool true);
    ("deps.map(k, k)", V.list [ V.String "score_fraud"; V.String "lookup" ]);
    ("size(deps.score_fraud.output.flags)", V.Int 1L);
    ("now.getHours('Pacific/Auckland')", V.Int 22L);
    ("now - timestamp('2026-11-21T09:00:00Z') < duration('1h')", V.Bool true);
  ]

let name_cases =
  [
    ("a.b.c", V.Int 1L (* the longest bound prefix, "a.b", wins *));
    ("a['b'].c", V.Int 2L);
    ("x", V.Int 10L);
    ("[1, 2].map(x, x * 2)", V.list [ V.Int 2L; V.Int 4L ] (* x is shadowed *));
    ("[1, 2].map(x, .x)", V.list [ V.Int 10L; V.Int 10L ] (* .x is the global *));
    ("type(1) == int && type('a') == string && type(type) == type", V.Bool true);
    ("type(now) == google.protobuf.Timestamp", V.Bool true);
  ]

let semantics =
  [
    ("1 + 2 * 3", V.Int 7L);
    ("7 / 2", V.Int 3L);
    ("-7 / 2", V.Int (-3L));
    ("-7 % 3", V.Int (-1L));
    ("7u / 2u", V.Uint 3L);
    ("1.0 / 0.0", V.Double Float.infinity);
    ("1 == 1u && 1u == 1.0 && 1 != 2", V.Bool true);
    ("1 < 1.5 && 2u > 1", V.Bool true);
    ("[1, 2] == [1.0, 2u]", V.Bool true);
    ("{1: 'a'}[1u]", V.String "a");
    ("{1: 'a'}[1.0]", V.String "a");
    ("'a' + 'b' == 'ab'", V.Bool true);
    ("b'a' + b'b'", V.Bytes "ab");
    ("[1] + [2]", V.list [ V.Int 1L; V.Int 2L ]);
    ("size('héllo')", V.Int 5L);
    ("size(b'h\\xc3\\xa9')", V.Int 3L);
    ("'hello'.startsWith('he') && 'hello'.endsWith('lo') && 'hello'.contains('ell')", V.Bool true);
    ("'abc123'.matches('[a-z]+[0-9]+')", V.Bool true);
    ("matches('xyz', '^y')", V.Bool false);
    ("1 / 0 > 0 || true", V.Bool true (* errors are absorbed *));
    ("true || 1 / 0 > 0", V.Bool true);
    ("1 / 0 > 0 && false", V.Bool false);
    ("[1, 0].exists(x, 1 / x == 1)", V.Bool true);
    ("[0, 1].all(x, 1 / x > 5)", V.Bool false);
    ("[1, 2, 3].exists_one(x, x > 2)", V.Bool true);
    ("[1, 2, 3].filter(x, x % 2 == 1)", V.list [ V.Int 1L; V.Int 3L ]);
    ("[1, 2, 3].map(x, x > 1, x * 10)", V.list [ V.Int 20L; V.Int 30L ]);
    ("{'a': 1, 'b': 2}.transformMap(k, v, v * 2)", V.map [ (V.String "a", V.Int 2L); (V.String "b", V.Int 4L) ]);
    ("['a', 'b'].transformList(i, v, v + string(i))", V.list [ V.String "a0"; V.String "b1" ]);
    ("int('-42') + int(3.9) + int(-3.9)", V.Int (-42L));
    ("uint('18446744073709551615')", V.Uint (-1L));
    ("double('1e3')", V.Double 1000.);
    ("string(1.5) + string(10u) + string(true)", V.String "1.510true");
    ("string(b'\\xc3\\xa9')", V.String "\xc3\xa9");
    ("bool('true') && !bool('0')", V.Bool true);
    ("dyn(1) == 1", V.Bool true);
    ("duration('1h30m').getMinutes()", V.Int 90L);
    ("duration('1.234s').getMilliseconds()", V.Int 234L);
    ("string(duration('-1.5s'))", V.String "-1.5s");
    ("timestamp('2009-02-13T23:31:30Z').getDayOfWeek()", V.Int 5L);
    ("timestamp('2009-02-13T23:31:30Z').getDate('+11:00')", V.Int 14L);
    ("string(timestamp('2009-02-13T23:31:30.120+01:00'))", V.String "2009-02-13T22:31:30.12Z");
    ("int(timestamp('1970-01-02T00:00:00Z'))", V.Int 86400L);
  ]

let errors =
  [
    ("1 + 'a'", (1, 1), "no matching overload for '_+_' applied to (int, string)");
    ("x + y", (1, 5), "undeclared reference to 'y'");
    ("[1, 2][5]", (1, 1), "index out of range: 5");
    ("{'a': 1}.b", (1, 10), "no such key: 'b'");
    ("deps.lookup.output.missing", (1, 20), "no such key: 'missing'");
    ("1 / 0", (1, 1), "divide by zero");
    ("1 % 0", (1, 1), "modulus by zero");
    ("9223372036854775807 + 1", (1, 1), "overflow");
    ("-(-9223372036854775808)", (1, 1), "overflow");
    ("0u - 1u", (1, 1), "overflow");
    ("int(1e19)", (1, 1), "range");
    ("int('1x')", (1, 1), "cannot convert");
    ("'a'.size(1)", (1, 1), "no matching overload");
    ("foo(1)", (1, 1), "undeclared function 'foo'");
    ("x ? 1 : 2", (1, 1), "no matching overload");
    ("!x", (1, 1), "no matching overload");
    ("{1: 2, 1u: 3}", (1, 8), "repeated key");
    ("{[1]: 2}", (1, 2), "unsupported map key type 'list'");
    ("'a'.matches('(')", (1, 1), "invalid regular expression");
    ("a.Msg{}", (1, 1), "unknown message type 'a.Msg'");
    ("has(x)", (1, 5), "field selection");
    ("[1].all(x, x)", (1, 12), "no matching overload");
    ("1.exists(x, true)", (1, 1), "cannot range");
    ("timestamp('2009-02-30T00:00:00Z')", (1, 1), "invalid timestamp");
    ("duration('1y')", (1, 1), "invalid duration");
    ("timestamp('9999-12-31T23:59:59Z') + duration('1s')", (1, 1), "overflow");
    ("now.getHours('Mars/Olympus')", (1, 1), "unknown time zone");
    ("now.getHours('../etc/passwd')", (1, 1), "unknown time zone");
    ("[1, 2].map(x, x / 0)", (1, 15), "divide by zero");
  ]

let functions =
  [
    ( "greet",
      function [ V.String s ] -> Ok (V.String ("hi " ^ s)) | _ -> Error "greet expects a string" );
    ("math.max", function [ V.Int a; V.Int b ] -> Ok (V.Int (max a b)) | _ -> Error "math.max: bad arguments");
    ("size", fun _ -> Ok (V.Int 99L) (* overrides the standard size *));
  ]

let function_cases =
  [
    ("greet('bob')", V.String "hi bob");
    ("'bob'.greet()", V.String "hi bob");
    ("math.max(3, 7)", V.Int 7L);
    ("size([1])", V.Int 99L);
  ]

let custom_functions () =
  List.iter (check ~vars ~functions) function_cases;
  check_error ~functions ("greet(1)", (1, 1), "greet expects a string");
  check_error ~functions ("math.min(1, 2)", (1, 1), "undeclared reference to 'math'")

let containers () =
  let vars = function "pkg.x" -> Some (V.Int 1L) | "x" -> Some (V.Int 2L) | _ -> None in
  check ~vars ~container:"pkg.sub" ("x", V.Int 1L);
  check ~vars ~container:"pkg" (".x", V.Int 2L);
  check ~vars ("x", V.Int 2L);
  let functions = [ ("pkg.f", fun _ -> Ok (V.String "pkg.f")) ] in
  check ~functions ~container:"pkg" ("f()", V.String "pkg.f")

let value_printing () =
  let cases =
    [
      (V.Double 1.0, "1.0");
      (V.Double 0.1, "0.1");
      (V.Double 1e21, "1e+21");
      (V.Uint 5L, "5u");
      (V.String "a\"b", {|"a\"b"|});
      (V.Bytes "\xff", {|b"\xff"|});
      (V.list [ V.Int 1L; V.Null ], "[1, null]");
    ]
  in
  List.iter (fun (v, s) -> Alcotest.(check string) s s (V.to_string v)) cases;
  Alcotest.(check string)
    "map order" {|{"b": 1, "a": 2}|}
    (V.to_string (V.of_json (`Assoc [ ("b", `Int 1); ("a", `Int 2) ])))

let () =
  Alcotest.run "cel eval"
    [
      ("json", [ cases "conditions over task outputs" (check ~vars) json_cases ]);
      ("names", [ cases "resolution and shadowing" (check ~vars) name_cases; ("containers", `Quick, containers) ]);
      ("semantics", [ cases "operators, functions, macros" (check ~vars) semantics ]);
      ("errors", [ cases "messages and locations" (check_error ~vars) errors ]);
      ("functions", [ ("extension functions", `Quick, custom_functions) ]);
      ("values", [ ("printing and JSON", `Quick, value_printing) ]);
    ]
