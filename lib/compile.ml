let load_path ?extra_paths path =
  let extra_paths = match extra_paths with Some p -> p | None -> [] in
  if Util.ends_with path ".sab" then begin
    let ic = open_in_bin path in
    let len = in_channel_length ic in
    let s = really_input_string ic len in
    close_in ic;
    Sab.decode s
  end
  else Flattener.parse_file ~extra_paths path

let load_source ?filename source =
  let filename = match filename with Some f -> f | None -> "<string>" in
  Flattener.parse_string ~filename source

let verify m = Referee.verify m

let set_fn_size_limit n = Referee.fn_size_limit := n
