module String_map = Descriptor.String_map

type t = {
  messages : Descriptor.message String_map.t;
  enums : Descriptor.enum String_map.t;
  decode_any : (string -> string -> (Value.t, string) result) option;
}

let empty = { messages = String_map.empty; enums = String_map.empty; decode_any = None }

let add_message t (m : Descriptor.message) =
  { t with messages = String_map.add m.full_name m t.messages }

let add_enum t (e : Descriptor.enum) = { t with enums = String_map.add e.enum_name e t.enums }
let with_any_decoder t f = { t with decode_any = Some f }
let decode_any t = t.decode_any
let find_message t name = String_map.find_opt name t.messages
let find_enum t name = String_map.find_opt name t.enums
let messages t = List.map snd (String_map.bindings t.messages)
let enums t = List.map snd (String_map.bindings t.enums)

let merge a b =
  {
    messages = String_map.union (fun _ x _ -> Some x) a.messages b.messages;
    enums = String_map.union (fun _ x _ -> Some x) a.enums b.enums;
    decode_any = (match a.decode_any with Some f -> Some f | None -> b.decode_any);
  }
