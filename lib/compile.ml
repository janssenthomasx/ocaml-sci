let load_path ?extra_paths ?contents ?root_lines path =
  let extra_paths = match extra_paths with Some p -> p | None -> [] in
  if Util.ends_with path ".sab" then begin
    let ic = open_in_bin path in
    let s = Util.read_channel_capped ic path in
    close_in ic;
    Sab.decode s
  end
  else Flattener.parse_file ~extra_paths ?contents ?root_lines path

let load_source ?filename source =
  let filename = match filename with Some f -> f | None -> "<string>" in
  Flattener.parse_string ~filename source

let verify m = Referee.verify m

let default_fn_size_warn = Referee.default_fn_size_warn

let default_fn_size_limit = Referee.default_fn_size_limit

let fn_size_warn () = !Referee.fn_size_warn

let fn_size_limit () = !Referee.fn_size_limit

(* Thresholds must be positive: 0 does not disable the guard. *)
let set_fn_size_warn n =
  if n <= 0 then invalid_arg "fn-size warn threshold must be positive";
  Referee.fn_size_warn := n

let set_fn_size_limit n =
  if n <= 0 then invalid_arg "fn-size error threshold must be positive";
  Referee.fn_size_limit := n
