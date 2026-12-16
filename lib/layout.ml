(* Struct layout calculator ([sa layout], sci design section 3.6b).

   Alignment rules: i8/u8 align 1, i16/u16 align 2, i32/u32/f32
   align 4, i64/u64/f64/ptr/blob_handle align 8 (4 on 32-bit
   targets), v128 align 16.  Field sizes are the primitive sizes;
   the struct size is rounded up to its maximum alignment. *)

open Sa_types

let align_of ~target_bits = function
  | I1 | I8 | U8 -> 1
  | I16 | U16 -> 2
  | I32 | U32 | F32 -> 4
  | I64 | U64 | F64 | Blob_handle -> 8
  | Ptr -> if target_bits = 32 then 4 else 8
  | V128 -> 16
  | Void -> 1

let size_of ty = prim_type_bytes ty

let align_up n a = ((n + a - 1) / a) * a

(** Returns (fields with offsets, total size, struct alignment).
    Each field entry is (name, offset, size, align). *)
let layout ~target_bits fields =
  let offset = ref 0 in
  let max_align = ref 1 in
  let laid =
    List.map
      (fun (name, ty) ->
         let input_align = size_of ty in
         ignore input_align;
         let al = align_of ~target_bits ty in
         max_align := max !max_align al;
         offset := align_up !offset al;
         let off = !offset in
         offset := off + size_of ty;
         (name, off, size_of ty, al))
      fields
  in
  let total = align_up !offset !max_align in
  (laid, total, !max_align)

let parse_fields s =
  let s = String.trim s in
  if s = "" then []
  else
    List.map
      (fun part ->
         let part = String.trim part in
         match Util.split_once_outside_quotes part ':' with
         | (nm, Some ty) ->
             let nm = String.trim nm in
             let ty = String.trim ty in
             (match parse_nominal_type ty with
              | Ok (t, _) -> (nm, t)
              | Error _ ->
                  Trap.raise_report
                    (Trap.make Trap.Unsupported_type
                       ~message:(Printf.sprintf "unknown layout field type '%s'" ty) ()))
         | _ ->
             Trap.raise_report
               (Trap.make Trap.Unsupported_type
                  ~message:(Printf.sprintf "layout field must be name:type, got '%s'" part) ()))
      (Util.split_on_char ',' s)

let render_text ~name ~target_bits fields =
  let (laid, total, _align) = layout ~target_bits fields in
  let b = Buffer.create 256 in
  Buffer.add_string b (Printf.sprintf "#def %s_SIZE = %d\n" name total);
  List.iter
    (fun (fname, off, _sz, _al) ->
       Buffer.add_string b (Printf.sprintf "#def %s_%s = +%d\n" name fname off))
    laid;
  Buffer.contents b

let render_json ~name ~target_bits fields =
  let (laid, total, align) = layout ~target_bits fields in
  let esc = Trap.json_escape in
  let fields_json =
    String.concat ", "
      (List.map
         (fun (fname, off, sz, al) ->
            Printf.sprintf
              "{\"name\":\"%s\",\"offset\":%d,\"size\":%d,\"align\":%d}"
              (esc fname) off sz al)
         laid)
  in
  Printf.sprintf
    "{\"name\":\"%s\",\"size\":%d,\"align\":%d,\"target_bits\":%d,\"fields\":[%s]}"
    (esc name) total align target_bits fields_json
