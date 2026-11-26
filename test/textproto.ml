(* A small reader for protobuf text format, enough for cel-spec's test data:
   messages, scalars, strings (with escapes and implicit concatenation),
   lists, and [type.url/Name] extension/Any field names. *)

type node = Scalar of string | Str of string | Msg of (string * node) list

exception Parse_error of int * string

let is_ident_char c =
  c = '_' || c = '.' || c = '-' || c = '+'
  || (c >= 'a' && c <= 'z')
  || (c >= 'A' && c <= 'Z')
  || (c >= '0' && c <= '9')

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
            Buffer.add_char b (Char.chr (int_of_string ("0o" ^ String.sub s (i + 1) (!j - i - 1))));
            go !j
        | c -> simple c
  in
  go 0;
  Buffer.contents b

let parse src =
  let n = String.length src in
  let pos = ref 0 in
  let rec skip () =
    if !pos < n then
      match src.[!pos] with
      | ' ' | '\t' | '\n' | '\r' | ',' | ';' ->
          incr pos;
          skip ()
      | '#' ->
          (match String.index_from_opt src !pos '\n' with Some j -> pos := j | None -> pos := n);
          skip ()
      | _ -> ()
  in
  let peek () =
    skip ();
    if !pos < n then Some src.[!pos] else None
  in
  let fail msg = raise (Parse_error (!pos, msg)) in
  let ident () =
    skip ();
    let start = !pos in
    while !pos < n && is_ident_char src.[!pos] do
      incr pos
    done;
    if !pos = start then fail "expected identifier";
    String.sub src start (!pos - start)
  in
  let string () =
    let buf = Buffer.create 16 in
    let rec more () =
      match peek () with
      | Some (('"' | '\'') as q) ->
          let start = !pos + 1 in
          let j = ref start in
          while src.[!j] <> q do
            if src.[!j] = '\\' then j := !j + 2 else incr j
          done;
          Buffer.add_string buf (unescape (String.sub src start (!j - start)));
          pos := !j + 1;
          more ()
      | _ -> ()
    in
    more ();
    Str (Buffer.contents buf)
  in
  let rec fields close =
    let rec loop acc =
      match peek () with
      | None -> if close = None then List.rev acc else fail "unexpected end"
      | Some c when Some c = close ->
          incr pos;
          List.rev acc
      | Some '[' ->
          incr pos;
          let start = !pos in
          let j = String.index_from src start ']' in
          let name = String.sub src start (j - start) in
          pos := j + 1;
          loop (field name acc)
      | Some _ ->
          let name = ident () in
          loop (field name acc)
    in
    loop []
  and field name acc =
    (match peek () with Some ':' -> incr pos | _ -> ());
    match peek () with
    | Some '[' ->
        incr pos;
        let rec items acc =
          match peek () with
          | Some ']' ->
              incr pos;
              acc
          | _ -> items ((name, value ()) :: acc)
        in
        items acc
    | _ -> (name, value ()) :: acc
  and value () =
    match peek () with
    | Some '{' ->
        incr pos;
        Msg (fields (Some '}'))
    | Some '<' ->
        incr pos;
        Msg (fields (Some '>'))
    | Some ('"' | '\'') -> string ()
    | _ -> Scalar (ident ())
  in
  Msg (fields None)

let parse_file file = parse (In_channel.with_open_bin file In_channel.input_all)

(* Accessors *)

let fields = function Msg fs -> fs | _ -> []
let all name node = List.filter_map (fun (k, v) -> if k = name then Some v else None) (fields node)
let find name node = List.assoc_opt name (fields node)
let str name node = match find name node with Some (Str s) -> Some s | _ -> None
let has name node = List.mem_assoc name (fields node)

let bool name node =
  match find name node with Some (Scalar "true") -> true | _ -> false
