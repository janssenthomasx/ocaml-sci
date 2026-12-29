(* SLA-generated SA has one definition header per line. Only explicit
   @export definitions are bare-name ABI entries; ordinary helpers are
   crate-local and external declarations have no body. Do not reject all
   weak symbols: the SA backend legitimately emits weak local helpers. *)
let exported_definitions sa =
  String.split_on_char '\n' sa
  |> List.filter_map (fun line ->
         let line = String.trim line in
         let prefix = "@export " in
         if String.starts_with ~prefix line && String.ends_with ~suffix:":" line then
           match String.index_opt line '(' with
           | Some i ->
               Some (String.trim
                       (String.sub line (String.length prefix)
                          (i - String.length prefix)))
           | None -> None
         else None)

let duplicate_definition units =
  let seen = Hashtbl.create 32 in
  let duplicate = ref None in
  List.iter
    (fun (path, names) ->
       List.iter
         (fun name ->
            match Hashtbl.find_opt seen name with
            | Some previous when !duplicate = None ->
                duplicate := Some
                  (Printf.sprintf
                     "duplicate SLA public definition '%s' in %s and %s; \
                      refusing order-dependent weak-symbol binding"
                     name previous path)
            | Some _ -> ()
            | None -> Hashtbl.add seen name path)
         names)
    units;
  !duplicate
