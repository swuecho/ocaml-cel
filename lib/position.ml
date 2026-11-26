type t = { offset : int; line : int; column : int }

type loc = { start : t; stop : t }

let none = { offset = 0; line = 1; column = 1 }
let no_loc = { start = none; stop = none }

(* A table of line starts, so that offsets can be turned into line and column
   numbers without rescanning the source from the start each time. *)
type table = { source : string; line_starts : int array }

let table source =
  let starts = ref [ 0 ] in
  String.iteri (fun i c -> if c = '\n' then starts := (i + 1) :: !starts) source;
  { source; line_starts = Array.of_list (List.rev !starts) }

(* Index of the last line start <= offset. *)
let line_index t offset =
  let a = t.line_starts in
  let lo = ref 0 and hi = ref (Array.length a - 1) in
  while !lo < !hi do
    let mid = (!lo + !hi + 1) / 2 in
    if a.(mid) <= offset then lo := mid else hi := mid - 1
  done;
  !lo

(* Columns count Unicode code points (UTF-8 continuation bytes are skipped),
   so that a column matches what an editor shows for non-ASCII text. *)
let of_offset t offset =
  let offset = max 0 (min offset (String.length t.source)) in
  let li = line_index t offset in
  let start = t.line_starts.(li) in
  let column = ref 1 in
  for i = start to offset - 1 do
    if Char.code t.source.[i] land 0xC0 <> 0x80 then incr column
  done;
  { offset; line = li + 1; column = !column }

let pp ppf p = Format.fprintf ppf "%d:%d" p.line p.column
let to_string p = Format.asprintf "%a" pp p
