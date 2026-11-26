module Position = Position
module Ast = Ast

type error = Parser.error = { pos : Position.t; message : string }

let default_max_depth = Parser.default_max_depth
let parse = Parser.parse
let to_string = Printer.to_string
let error_to_string e = Printf.sprintf "%d:%d: %s" e.pos.line e.pos.column e.message
let pp_error ppf e = Format.pp_print_string ppf (error_to_string e)

let format_error ~source e =
  let line_start =
    match String.rindex_from_opt source (e.pos.offset - 1) '\n' with
    | Some i -> i + 1
    | None -> 0
    | exception Invalid_argument _ -> 0
  in
  let line_end =
    match String.index_from_opt source line_start '\n' with
    | Some i -> i
    | None -> String.length source
  in
  let line = String.sub source line_start (line_end - line_start) in
  (* Pad with the same whitespace as the line, so tabs line up. *)
  let pad = Buffer.create 16 in
  let col = ref 1 in
  String.iter
    (fun c ->
      if !col < e.pos.column && Char.code c land 0xC0 <> 0x80 then (
        Buffer.add_char pad (if c = '\t' then '\t' else ' ');
        incr col))
    line;
  Printf.sprintf "%s\n | %s\n | %s^" (error_to_string e) line (Buffer.contents pad)

module Time = Time
module Value = Value
module Descriptor = Descriptor
module Types = Types
module Message = Message

type eval_error = Eval.error = { message : string; loc : Position.loc }
type func = Eval.func

let eval = Eval.eval

let error_of_eval (e : eval_error) = { pos = e.loc.start; message = e.message }

let evaluate ?max_depth ?vars ?functions ?container ?types source =
  match parse ?max_depth source with
  | Error e -> Error e
  | Ok expr -> (
      match eval ?vars ?functions ?container ?types expr with
      | Ok v -> Ok v
      | Error e -> Error (error_of_eval e))
