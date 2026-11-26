# ocaml-cel

A parser and evaluator for [CEL](https://github.com/google/cel-spec),
Google's Common Expression Language, in OCaml. It turns an expression such
as

```
deps["score_fraud"].output.score < 90 && !(user.email in banned)
```

into a typed AST with source positions, prints ASTs back to CEL source, and
evaluates them against variable bindings — JSON-like data, or protocol
buffer messages.

The lexer and recursive-descent parser are hand-written, following the
grammar and lexis in cel-spec's
[`doc/langdef.md`](https://github.com/google/cel-spec/blob/master/doc/langdef.md);
the evaluator follows its "Evaluation" and "Standard Definitions" sections.
It comes as two opam packages:

- `cel`: parser, printer and evaluator. Its one runtime dependency is
  [`re`](https://github.com/ocaml/ocaml-re) (pure OCaml), for `matches()`.
- `cel-proto`: loads `.proto` schemas and reads and writes the protobuf
  binary format, using [ocaml-protoc](https://github.com/mransan/ocaml-protoc)'s
  compiler library and its `pbrt` runtime.

OCaml ≥ 4.14; the tests use alcotest.

## Usage

```ocaml
let source = {|deps["score_fraud"].output.score < 90|}

let deps =
  Cel.Value.of_json
    (`Assoc [ ("score_fraud", `Assoc [ ("output", `Assoc [ ("score", `Int 42) ]) ]) ])

let () =
  match Cel.evaluate ~vars:(function "deps" -> Some deps | _ -> None) source with
  | Ok (Cel.Value.Bool b) -> Printf.printf "condition is %b\n" b
  | Ok v -> Printf.printf "not a bool: %s\n" (Cel.Value.to_string v)
  | Error err -> prerr_endline (Cel.format_error ~source err)
```

`Cel.parse` and `Cel.eval` do the two steps separately, so an expression
can be parsed (and checked for syntax errors) once, when it is stored, and
evaluated many times. `Cel.to_string` prints an AST back to CEL source and
`Cel.Ast.to_sexp` dumps it for debugging.

Parse and evaluation errors carry a position (byte offset, line, and column
counted in Unicode code points) and a message; for evaluation errors, it is
the position of the sub-expression that failed. `Cel.format_error` adds the
source line and a caret:

```
1:20: no such key: 'missing'
 | deps.lookup.output.missing
 |                    ^
```

The API is in [`lib/cel.mli`](lib/cel.mli), values in
[`lib/value.mli`](lib/value.mli) and the AST in [`lib/ast.mli`](lib/ast.mli).

### Values and bindings

`Cel.Value.t` has a constructor per CEL type: `Null`, `Bool`, `Int`, `Uint`
(unsigned, in an `int64`), `Double`, `String`, `Bytes`, `List`, `Map`,
`Timestamp`, `Duration`, `Type` and `Message`. `Cel.Value.of_json` takes the same type
as `Yojson.Basic.t`, so JSON read with yojson converts directly.

Variables come from `~vars : string -> Value.t option`. Names may be dotted
(`"a.b"`); a dotted name in an expression resolves to the longest bound
prefix, the rest being field selection, and `~container:"pkg"` makes `x`
look up `pkg.x` before `x`.

Extension functions are passed as `~functions:[ ("name", f) ]` with
`f : Value.t list -> (Value.t, string) result`. Both `name(a, b)` and
`a.name(b)` call `f [a; b]`; a name may be qualified (`"math.max"`), and a
function given here replaces a standard function of the same name.

### Protocol buffer messages

```ocaml
let types =
  Cel_proto.load ~include_dirs:[ "proto" ] [ "acme/order.proto" ] |> Result.get_ok

let order = Cel_proto.decode types "acme.Order" bytes |> Result.get_ok

let () =
  Cel.evaluate ~types ~container:"acme"
    ~vars:(function "order" -> Some order | _ -> None)
    {|order.status == Status.PAID && has(order.coupon)
      && order.items.exists(i, i.price > 100.0)|}
  |> ignore
```

`Cel_proto.load` parses the files and their imports (from `~include_dirs`,
or in-memory `~sources`) and returns a `Cel.Types.t` for `~types`. The
well-known types (`google/protobuf/timestamp.proto`, `any.proto`,
`duration.proto`, `struct.proto`, `wrappers.proto`, `empty.proto`,
`field_mask.proto`) are built in. Messages are dynamic, not generated code:
a message is a `Cel.Value.Message` holding its descriptor and set fields,
and `Cel_proto.decode` / `encode` / `encode_as` convert to and from the
binary format.

In expressions, `pkg.Msg{field: x}` builds a message, checking each value
against the field's type (int32 ranges, float rounding, message types);
`m.f` reads a field, giving its default when unset; `has(m.f)` follows
proto2 and proto3 presence rules (proto3 `optional`, oneofs, wrappers);
`pkg.Msg` is a type value and `pkg.Enum.VALUE` an int. Well-known types are
CEL values, not messages: a `google.protobuf.Timestamp` field reads as a
`timestamp`, wrappers as their primitive or `null` when unset, `Struct` as
a map, `Value` as JSON-like data, `Any` as the message it holds.

The schema types in `Cel.Descriptor` are plain data, so the `cel` package
can evaluate messages without `cel-proto`, given descriptors built by hand
and values built with `Cel.Message.make`.

## What is supported

**Syntax** — the whole grammar of `langdef.md`:

- Literals: `int` (decimal and `0x` hex, the full 64-bit range including
  `-9223372036854775808`), `uint` (`u`/`U` suffix), `double`, `bool`,
  `null`, strings and bytes in every quote form (`'…'`, `"…"`, `'''…'''`,
  `"""…"""`), raw strings and bytes (`r`, `b`, `br` in either case), and all
  escapes with their string and bytes meanings. Invalid escapes, surrogates
  and out-of-range code points are errors, as are `\u`/`\U` in bytes
  literals (as in cel-go).
- Identifiers and the leading-dot form `.a.b`, member access, indexing,
  global and receiver calls, list and map literals, message construction
  `a.b.Msg{field: x}`, unary `!` and `-`, all binary operators with CEL's
  precedence and associativity, `in`, and `?:`.
- Backquoted field names, ``m.`content-type` ``, `//` comments.
- Keywords (`true false null in`) are rejected as identifiers, field names
  and function names; reserved words (`as break const … while`) are rejected
  as identifiers and global function names but allowed as field names and
  receiver-call names, as the spec says.
- A nesting limit (`?max_depth`, default 250), so hostile input cannot
  exhaust the stack.

**Evaluation:**

- CEL's heterogeneous equality (`1 == 1u == 1.0`, `{1: x}[1.0]`), ordering
  across numeric types, NaN semantics, overflow errors on `int`/`uint`
  arithmetic and conversions, `divide by zero` / `modulus by zero`.
- Commutative `&&` and `||`: a deciding operand wins over an error in the
  other one (`1/0 > 0 || true` is `true`).
- Macros: `has(e.f)`, `all`, `exists`, `exists_one` / `existsOne`, `filter`,
  `map` (two and three arguments), and the two-variable forms
  `all(i, v, p)`, `exists(i, v, p)`, `existsOne(i, v, p)`,
  `transformList(i, v, [p,] t)`, `transformMap(k, v, [p,] t)`.
- Standard functions: `size`, `contains`, `startsWith`, `endsWith`,
  `matches` (with `re`'s Perl syntax standing in for RE2), the conversions
  `int`, `uint`, `double`, `string`, `bytes`, `bool`, `dyn`, `type`,
  `timestamp`, `duration`, type values (`type(x) == int`), and timestamp
  and duration arithmetic, comparison and accessors (`getFullYear`,
  `getMonth`, `getDate`, `getDayOfMonth`, `getDayOfWeek`, `getDayOfYear`,
  `getHours`, `getMinutes`, `getSeconds`, `getMilliseconds`) with time zones
  as `UTC`, fixed offsets (`+05:30`) or IANA names read from the system's
  zoneinfo files (`/usr/share/zoneinfo`, or `$ZONEINFO`).
- Name resolution with containers, comprehension variables shadowing
  globals, and `.x` for the root scope.
- Protocol buffer messages (above): construction, field access with
  defaults, presence, equality, enums as ints, all the well-known types
  including `Any` packing and unpacking (an `Any` whose type cannot be
  resolved stays opaque and compares byte-wise).

`-` directly before a number literal is its sign, as in cel-go: `-1` is the
literal −1, `-x` and `-1u` are negations.

## What is not supported (yet)

- **Protobuf limits from ocaml-protoc's parser**: proto2 `group` fields,
  `extend` blocks nested in messages (and so proto2 extensions in
  general), and `[default = ...]` on `bytes` fields are rejected when
  loading. Strongly-typed enums (`type(e)` being the enum type, enum
  conversion functions) are not implemented: enums are ints, CEL's legacy
  behaviour. Messages other than the well-known types have no JSON
  conversion when assigned to a `google.protobuf.Value`.
- **Type-checking**: expressions are only checked when evaluated.
- **Unknowns / partial evaluation**, and evaluation cost limits: a
  pathological expression (nested comprehensions over large lists) is not
  stopped early.
- **Extension libraries** (strings, math, lists, sets, encoders, …) beyond
  the standard ones above; they can be added as `~functions`.
- The **optional-values extension** (`a.?b`, `[?x]`, …): rejected by the
  parser.
- `matches` uses `re`, which accepts most RE2 syntax but not all of it
  (no Unicode classes such as `\p{L}`); invalid patterns are evaluation
  errors.
- Time zones: dates past the last transition in the zoneinfo file keep that
  transition's offset (the POSIX TZ rule at the end of the file is not
  applied); system files usually run to 2037.
- Parsing reports only the first error; printing normalizes literal
  spelling and drops comments.

## Building and testing

```bash
dune build
```

```bash
dune test
```

There are four test executables:

- `test/test_cel.ml`: the parser — precedence and associativity, every
  literal form and escape, error positions and messages, reserved words,
  printing, and a parse → print → parse round trip, plus every expression
  in the cel-spec test files parsing and round-tripping.
- `test/test_eval.ml`: evaluation of JSON-shaped data, name resolution,
  operators, functions and macros, error messages and locations, extension
  functions and containers.
- `test/test_proto.ml`: `cel-proto` — messages built and read in
  expressions, defaults and presence, field type errors, the binary format
  checked byte for byte against hand-worked encodings (varints, zigzag,
  fixed-width, packed and unpacked repeated fields, maps, nested messages,
  wrappers, proto2 and proto3 rules), and encode/decode round trips.
- `test/test_conformance.ml`: the cel-spec "simple" conformance tests in
  `test/cel-spec/` (copied from `tests/simple/testdata` and `proto/` at
  cel-spec commit `3dd8162`, Apache 2.0, see `test/cel-spec/LICENSE`), with
  the conformance messages loaded through `cel-proto`. 1,872 tests pass.
  Skipped: the 18 tests of proto2 extensions, and the files for the
  type-checker, extension libraries and proto2 extensions. The proto2 test
  schema has its one `group` field removed and its one `bytes` default put
  back by the runner (see the comments in the copied file). Run it with
  `-v` from `test/` to list the skips:

```bash
cd test && ../_build/default/test/test_conformance.exe -v
```
