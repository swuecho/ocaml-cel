module V = Cel.Value

let schema =
  {|
syntax = "proto3";
package acme;

import "google/protobuf/timestamp.proto";
import "google/protobuf/wrappers.proto";
import "google/protobuf/struct.proto";
import "google/protobuf/any.proto";

enum Status {
  STATUS_UNSPECIFIED = 0;
  PAID = 1;
  SHIPPED = 2;
}

message Item {
  string sku = 1;
  int32 quantity = 2;
  double price = 3;
}

message Order {
  string id = 1;
  repeated Item items = 2;
  Status status = 3;
  google.protobuf.Timestamp created = 4;
  google.protobuf.StringValue coupon = 5;
  map<string, string> labels = 6;
  repeated int32 codes = 7;
  optional int64 priority = 8;
  google.protobuf.Struct extra = 9;
  oneof payment {
    string card = 10;
    string invoice = 11;
  }
  google.protobuf.Any detail = 12;
  sint64 delta = 13;
  fixed32 checksum = 14;
  uint64 big = 15;
  float ratio = 16;
}
|}

let proto2_schema =
  {|
syntax = "proto2";
package legacy;

message Settings {
  optional int32 retries = 1 [default = 3];
  optional string mode = 2 [default = "fast"];
  required bool enabled = 3;
  repeated int32 ports = 4;
  repeated int32 packed_ports = 5 [packed = true];
}
|}

let types =
  match
    Cel_proto.load
      ~sources:[ ("acme/order.proto", schema); ("legacy/settings.proto", proto2_schema) ]
      [ "acme/order.proto"; "legacy/settings.proto" ]
  with
  | Ok t -> t
  | Error e -> failwith e

let ok what = function Ok v -> v | Error e -> Alcotest.failf "%s: %s" what e
let value = Alcotest.testable V.pp (fun a b -> V.type_name a = V.type_name b && V.equal a b)

let eval ?(vars = fun _ -> None) src =
  match Cel.evaluate ~types ~container:"acme" ~vars src with
  | Ok v -> v
  | Error e -> Alcotest.failf "%S:\n%s" src (Cel.format_error ~source:src e)

let check ?vars (src, expected) = Alcotest.check value src expected (eval ?vars src)

let hex s = String.concat "" (List.init (String.length s) (fun i -> Printf.sprintf "%02x" (Char.code s.[i])))

let unhex h =
  String.init (String.length h / 2) (fun i -> Char.chr (int_of_string ("0x" ^ String.sub h (2 * i) 2)))

let order_src =
  {|Order{
    id: "o-1",
    items: [Item{sku: "a", quantity: 2, price: 9.5}, Item{sku: "b", quantity: 1, price: 1.0}],
    status: Status.PAID,
    created: timestamp("2026-11-21T09:30:00Z"),
    coupon: "XMAS",
    labels: {"channel": "web"},
    codes: [1, 150, 3],
    priority: 0,
    extra: {"source": "api", "attempt": 2},
    card: "visa",
    detail: Item{sku: "x"},
    delta: -2,
    checksum: 7u,
    big: 18446744073709551615u,
    ratio: 0.1
  }|}

let construction () =
  let order = eval order_src in
  let vars = function "order" -> Some order | _ -> None in
  List.iter (check ~vars)
    [
      ("order.id", V.String "o-1");
      ("order.items.map(i, double(i.quantity) * i.price)", V.list [ V.Double 19.0; V.Double 1.0 ]);
      ("order.status == Status.PAID && order.status == 1", V.Bool true);
      ("order.created.getHours()", V.Int 9L);
      ("order.coupon", V.String "XMAS");
      ("order.labels.channel", V.String "web");
      ("order.extra.attempt", V.Double 2.0 (* Struct numbers are doubles *));
      ("has(order.priority) && order.priority == 0", V.Bool true (* proto3 optional: presence *));
      ("has(order.card) && !has(order.invoice)", V.Bool true);
      ("order.detail.sku", V.String "x" (* Any unpacked *));
      ("type(order) == acme.Order && type(order.items[0]) == Item", V.Bool true);
      ("order.ratio == 0.1", V.Bool false (* float field: rounded to 32 bits *));
      ("order.ratio > 0.0999 && order.ratio < 0.1001", V.Bool true);
    ];
  (* defaults and presence *)
  List.iter check
    [
      ("Order{}.id", V.String "");
      ("Order{}.items", V.list []);
      ("Order{}.status", V.Int 0L);
      ("Order{}.coupon", V.Null (* unset wrapper *));
      ("Order{}.created", V.Timestamp { seconds = 0L; nanos = 0 });
      ("Order{}.labels", V.map []);
      ("Order{}.extra", V.map []);
      ("has(Order{}.coupon) || has(Order{}.id) || has(Order{}.items)", V.Bool false);
      ("has(Order{id: ''}.id)", V.Bool false (* proto3 zero value: unset *));
      ("Order{id: ''} == Order{}", V.Bool true);
      ("Order{card: 'x', invoice: 'y'}.card", V.String "" (* oneof: last one wins *));
      ("Item{quantity: 1} == Item{quantity: 1} && Item{quantity: 1} != Item{quantity: 2}", V.Bool true);
      ("legacy.Settings{}.retries", V.Int 3L);
      ("legacy.Settings{}.mode", V.String "fast");
      ("has(legacy.Settings{retries: 0}.retries)", V.Bool true (* proto2: explicit presence *));
      ("google.protobuf.Int64Value{value: 5}", V.Int 5L);
      ("google.protobuf.Timestamp{seconds: 60}", V.Timestamp { seconds = 60L; nanos = 0 });
    ]

let errors () =
  let error src needle =
    match Cel.evaluate ~types ~container:"acme" src with
    | Ok v -> Alcotest.failf "%S gave %s" src (V.to_string v)
    | Error e ->
        let n = String.length needle in
        let rec has i = i + n <= String.length e.message && (String.sub e.message i n = needle || has (i + 1)) in
        if not (has 0) then Alcotest.failf "%S: %s does not mention %S" src e.message needle
  in
  error "Order{nope: 1}" "no such field 'nope'";
  error "Order{}.nope" "no such field 'nope'";
  error "Order{id: 1}" "field 'id': expected string, got int";
  error "Item{quantity: 3000000000}" "range";
  error "Order{items: [1]}" "expected acme.Item";
  error "Order{labels: null}" "expected map";
  error "Nope{}" "unknown message type 'Nope'"

(* Wire format, checked against encodings worked out by hand. *)
let wire () =
  let enc v = hex (ok "encode" (Cel_proto.encode types v)) in
  Alcotest.(check string) "int32 150" "109601" (enc (eval "Item{quantity: 150}"));
  Alcotest.(check string) "string" "0a0161" (enc (eval "Item{sku: 'a'}"));
  Alcotest.(check string) "double" "19000000000000f83f" (enc (eval "Item{price: 1.5}"));
  Alcotest.(check string) "packed (proto3 default)" "3a0401960103" (enc (eval "Order{codes: [1, 150, 3]}"));
  Alcotest.(check string) "sint64 zigzag" "6803" (enc (eval "Order{delta: -2}"));
  Alcotest.(check string) "fixed32" "7507000000" (enc (eval "Order{checksum: 7u}"));
  Alcotest.(check string) "uint64 max" "78ffffffffffffffffff01" (enc (eval "Order{big: 18446744073709551615u}"));
  Alcotest.(check string) "proto3 optional zero is written" "4000" (enc (eval "Order{priority: 0}"));
  Alcotest.(check string) "enum" "1801" (enc (eval "Order{status: Status.PAID}"));
  Alcotest.(check string) "nested message" "12030a0161" (enc (eval "Order{items: [Item{sku: 'a'}]}"));
  Alcotest.(check string) "wrapper" "2a060a04584d4153" (enc (eval "Order{coupon: 'XMAS'}"));
  Alcotest.(check string) "timestamp" "22020801" (enc (eval "Order{created: timestamp(1)}"));
  Alcotest.(check string) "map entry" "32060a0161120162" (enc (eval "Order{labels: {'a': 'b'}}"));
  Alcotest.(check string) "proto2 unpacked" "20012002" (enc (eval "legacy.Settings{ports: [1, 2]}"));
  Alcotest.(check string) "proto2 packed" "2a020102" (enc (eval "legacy.Settings{packed_ports: [1, 2]}"));
  Alcotest.(check string) "proto2 required false is written" "1800" (enc (eval "legacy.Settings{enabled: false}"));
  (* decoding hand-written bytes, including unpacked input for a packed
     field and an unknown field (99) that is skipped *)
  let order = ok "decode" (Cel_proto.decode types "acme.Order" (unhex "0a026f31380138960138039806016805")) in
  Alcotest.check value "decoded" (eval "Order{id: 'o1', codes: [1, 150, 3], delta: -3}") order

let round_trip () =
  let order = eval order_src in
  let bytes = ok "encode" (Cel_proto.encode types order) in
  let back = ok "decode" (Cel_proto.decode types "acme.Order" bytes) in
  Alcotest.check value "decode (encode order)" order back;
  let settings = eval "legacy.Settings{retries: 0, enabled: true, ports: [1, 2], packed_ports: [3]}" in
  let back = ok "decode" (Cel_proto.decode types "legacy.Settings" (ok "encode" (Cel_proto.encode types settings))) in
  Alcotest.check value "proto2" settings back;
  (* well-known types *)
  let ts = V.Timestamp { seconds = 1L; nanos = 5 } in
  Alcotest.check value "timestamp"
    ts
    (ok "decode" (Cel_proto.decode types "google.protobuf.Timestamp" (ok "encode" (Cel_proto.encode_as types "google.protobuf.Timestamp" ts))));
  let v = V.map [ (V.String "a", V.list [ V.Double 1.0; V.Null; V.Bool true ]) ] in
  Alcotest.check value "struct" v
    (ok "decode" (Cel_proto.decode types "google.protobuf.Struct" (ok "encode" (Cel_proto.encode_as types "google.protobuf.Struct" v))))

let load_errors () =
  (match Cel_proto.load ~sources:[ ("a.proto", "syntax = \"proto3\"; message A { int32 x = 1 ") ] [ "a.proto" ] with
  | Ok _ -> Alcotest.fail "expected a parse error"
  | Error _ -> ());
  (match Cel_proto.load [ "missing.proto" ] with
  | Ok _ -> Alcotest.fail "expected a missing-file error"
  | Error e -> Alcotest.(check bool) "mentions the file" true (String.length e > 0));
  match Cel_proto.decode types "acme.Order" "\x0a\x05ab" with
  | Ok _ -> Alcotest.fail "expected a decoding error"
  | Error _ -> ()

let () =
  Alcotest.run "cel-proto"
    [
      ("messages", [ ("construction, fields, defaults", `Quick, construction); ("errors", `Quick, errors) ]);
      ("wire", [ ("encodings", `Quick, wire); ("round trips", `Quick, round_trip) ]);
      ("load", [ ("errors", `Quick, load_errors) ]);
    ]
