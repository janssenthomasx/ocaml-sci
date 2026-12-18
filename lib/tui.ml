(* sa_std_tui core (interp side): cell buffer with diff rendering,
   truecolor SGR output, raw-mode/alt-screen session control and
   key/mouse event parsing.  This is an ocaml-sci extension family
   (sci sa_std has no tui externs); the ASM side in tui_asm.ml mirrors
   these semantics byte for byte.  ABI is documented in docs/TUI.md.

   Status codes follow the sa_term family: 0 ok, 1 invalid argument,
   2 bad handle, 3 out of range, 5 capacity, 6 io error, 8 not a tty,
   9 output buffer too small (out_len still written). *)

external signal_watch_c : int -> int = "sa_signal_watch_c"
external signal_default_c : int -> int = "sa_signal_default_c"
external signal_peek_c : int -> int = "sa_signal_peek_c"
external winsize_get_c : int -> int = "sa_pty_winsize_get"

let sigwinch = 28
let winch_users = ref 0

type cell = { cp : int; fg : int; bg : int; attrs : int }

let default_cell = { cp = 32; fg = 0xFFFFFFFF; bg = 0xFFFFFFFF; attrs = 0 }
let invalid_cell = { cp = -1; fg = 0; bg = 0; attrs = 0 }

let max_cols = 512
let max_rows = 256
let max_sessions = 16
let max_queue = 4096

type session = {
  mutable cols : int;
  mutable rows : int;
  mutable cur : cell array;
  mutable prev : cell array;
  mutable entered : bool;
  mutable saved : Unix.terminal_io option;
  mutable queue : string; (* pending input bytes, parser consumes head *)
  mutable cursor : (int * int * bool) option;
  out : Buffer.t; (* persistent render scratch, reset per frame *)
}

let create_session cols rows =
  let n = cols * rows in
  { cols; rows;
    cur = Array.make n default_cell;
    prev = Array.make n invalid_cell;
    entered = false; saved = None; queue = ""; cursor = None;
    out = Buffer.create 4096 }

let valid_size cols rows =
  cols >= 1 && cols <= max_cols && rows >= 1 && rows <= max_rows

let invalidate s = Array.fill s.prev 0 (Array.length s.prev) invalid_cell

let clear s = Array.fill s.cur 0 (Array.length s.cur) default_cell

let resize s cols rows =
  let cur = Array.make (cols * rows) default_cell in
  let w = min cols s.cols and h = min rows s.rows in
  for y = 0 to h - 1 do
    for x = 0 to w - 1 do
      cur.(y * cols + x) <- s.cur.(y * s.cols + x)
    done
  done;
  s.cols <- cols; s.rows <- rows; s.cur <- cur;
  s.prev <- Array.make (cols * rows) invalid_cell

let set_cell s x y cp fg bg attrs =
  if x < 0 || x >= s.cols || y < 0 || y >= s.rows then 3
  else if cp < 0 || cp > 0x10FFFF || (cp >= 0xD800 && cp <= 0xDFFF) then 1
  else begin
    let cp = if cp = 0 then 32 else cp in
    s.cur.(y * s.cols + x) <- { cp; fg; bg; attrs = attrs land 0x7F };
    0
  end

(* UTF-8 decode one codepoint at [i]; returns (cp, width).  Invalid
   bytes decode as their byte value with width 1. *)
let utf8_decode str i =
  let n = String.length str in
  let b j = Char.code str.[j] in
  let cont j = j < n && b j land 0xC0 = 0x80 in
  let b0 = b i in
  if b0 < 0x80 then (b0, 1)
  else if b0 land 0xE0 = 0xC0 && cont (i + 1) then
    (((b0 land 0x1F) lsl 6) lor (b (i + 1) land 0x3F), 2)
  else if b0 land 0xF0 = 0xE0 && cont (i + 1) && cont (i + 2) then
    (((b0 land 0x0F) lsl 12) lor ((b (i + 1) land 0x3F) lsl 6)
     lor (b (i + 2) land 0x3F), 3)
  else if b0 land 0xF8 = 0xF0 && cont (i + 1) && cont (i + 2) && cont (i + 3)
  then
    (((b0 land 0x07) lsl 18) lor ((b (i + 1) land 0x3F) lsl 12)
     lor ((b (i + 2) land 0x3F) lsl 6) lor (b (i + 3) land 0x3F), 4)
  else (b0, 1)

let write_text s x y text fg bg attrs =
  if y < 0 || y >= s.rows || x < 0 || x >= s.cols then (3, 0)
  else begin
    let cx = ref x and cy = ref y and written = ref 0 in
    let i = ref 0 and n = String.length text in
    let stop = ref false in
    while !i < n && not !stop do
      let (cp, w) = utf8_decode text !i in
      i := !i + w;
      if cp = 10 then begin
        cx := x; incr cy;
        if !cy >= s.rows then stop := true
      end else if cp = 13 then cx := x
      else if cp < 32 || cp = 127 then ()
      else if !cx >= s.cols then stop := true
      else begin
        ignore (set_cell s !cx !cy cp fg bg attrs);
        incr cx; incr written
      end
    done;
    (0, !written)
  end

let set_cursor s x y visible =
  if x < 0 || x >= s.cols || y < 0 || y >= s.rows then 3
  else begin s.cursor <- Some (x, y, visible); 0 end

let attr_sgr = [ (1, "1"); (2, "2"); (4, "3"); (8, "4"); (16, "5");
                 (32, "7"); (64, "9") ]

let add_utf8 buf cp =
  if cp < 0x80 then Buffer.add_char buf (Char.chr cp)
  else if cp < 0x800 then begin
    Buffer.add_char buf (Char.chr (0xC0 lor (cp lsr 6)));
    Buffer.add_char buf (Char.chr (0x80 lor (cp land 0x3F)))
  end else if cp < 0x10000 then begin
    Buffer.add_char buf (Char.chr (0xE0 lor (cp lsr 12)));
    Buffer.add_char buf (Char.chr (0x80 lor ((cp lsr 6) land 0x3F)));
    Buffer.add_char buf (Char.chr (0x80 lor (cp land 0x3F)))
  end else begin
    Buffer.add_char buf (Char.chr (0xF0 lor (cp lsr 18)));
    Buffer.add_char buf (Char.chr (0x80 lor ((cp lsr 12) land 0x3F)));
    Buffer.add_char buf (Char.chr (0x80 lor ((cp lsr 6) land 0x3F)));
    Buffer.add_char buf (Char.chr (0x80 lor (cp land 0x3F)))
  end

(* Diff render: only cells that differ from the previous frame are
   emitted, each with an absolute cursor move and a full SGR reset +
   attrs + truecolor fg/bg.  Commits prev := cur. *)
let render_into s ~commit =
  let buf = s.out in
  Buffer.reset buf;
  let any = ref false in
  (* run coalescing: skip CUP when the previous emitted cell is the
     immediate left neighbour (not at row end, where terminal wrap is
     ambiguous), skip SGR when style is unchanged *)
  let expect = ref (-1) in
  let last_style = ref None in
  for y = 0 to s.rows - 1 do
    for x = 0 to s.cols - 1 do
      let i = y * s.cols + x in
      let c = s.cur.(i) in
      if c <> s.prev.(i) then begin
        any := true;
        if !expect <> i then
          Buffer.add_string buf
            (Printf.sprintf "\027[%d;%dH" (y + 1) (x + 1));
        expect := (if x + 1 < s.cols then i + 1 else -1);
        let style = (c.fg, c.bg, c.attrs) in
        if !last_style <> Some style then begin
        last_style := Some style;
        Buffer.add_string buf "\027[0";
        List.iter
          (fun (bit, code) ->
             if c.attrs land bit <> 0 then begin
               Buffer.add_char buf ';'; Buffer.add_string buf code
             end)
          attr_sgr;
        if c.fg <> 0xFFFFFFFF then
          Buffer.add_string buf
            (Printf.sprintf ";38;2;%d;%d;%d"
               ((c.fg lsr 16) land 0xFF) ((c.fg lsr 8) land 0xFF)
               (c.fg land 0xFF));
        if c.bg <> 0xFFFFFFFF then
          Buffer.add_string buf
            (Printf.sprintf ";48;2;%d;%d;%d"
               ((c.bg lsr 16) land 0xFF) ((c.bg lsr 8) land 0xFF)
               (c.bg land 0xFF));
        Buffer.add_char buf 'm'
        end;
        add_utf8 buf (if c.cp = 0 then 32 else c.cp)
      end
    done
  done;
  if !any then Buffer.add_string buf "\027[0m";
  (match s.cursor with
   | Some (cx, cy, vis) ->
       Buffer.add_string buf (Printf.sprintf "\027[%d;%dH" (cy + 1) (cx + 1));
       Buffer.add_string buf (if vis then "\027[?25h" else "\027[?25l")
   | None -> ());
  if commit then Array.blit s.cur 0 s.prev 0 (Array.length s.cur);
  buf

let render s = Buffer.contents (render_into s ~commit:true)

(* Peek at the diff size without committing (for truncation checks). *)
let render_peek s = Buffer.contents (render_into s ~commit:false)

let enter_seq = "\027[?1049h\027[?1000h\027[?1006h\027[?2004h\027[?25l\027[2J\027[H"
let leave_seq = "\027[?25h\027[?2004l\027[?1006l\027[?1000l\027[?1049l"

let write_all fd str =
  let b = Bytes.of_string str in
  let rec loop off =
    if off < Bytes.length b then begin
      let n = Unix.write fd b off (Bytes.length b - off) in
      if n <= 0 then raise (Unix.Unix_error (Unix.EIO, "write", ""));
      loop (off + n)
    end
  in
  loop 0

let enter s =
  if s.entered then 0
  else
    try
      let orig = Unix.tcgetattr Unix.stdin in
      let raw =
        { orig with
          Unix.c_ignbrk = false; c_brkint = false; c_parmrk = false;
          c_istrip = false; c_inlcr = false; c_igncr = false;
          c_icrnl = false; c_ixon = false; c_ixoff = false;
          c_opost = false; c_csize = 8; c_parenb = false; c_cread = true;
          c_isig = false; c_icanon = false; c_echo = false;
          c_echoe = false; c_echok = false; c_echonl = false;
          c_vmin = 1; c_vtime = 0 }
      in
      Unix.tcsetattr Unix.stdin Unix.TCSAFLUSH raw;
      (try write_all Unix.stdout enter_seq
       with e ->
         (try Unix.tcsetattr Unix.stdin Unix.TCSAFLUSH orig with _ -> ());
         raise e);
      s.saved <- Some orig;
      s.entered <- true;
      if !winch_users = 0 then ignore (signal_watch_c sigwinch);
      incr winch_users;
      invalidate s;
      0
    with
    | Unix.Unix_error (Unix.ENOTTY, _, _) -> 8
    | Unix.Unix_error _ -> 6

let leave s =
  if not s.entered then 0
  else begin
    s.entered <- false;
    decr winch_users;
    if !winch_users <= 0 then begin
      winch_users := 0;
      ignore (signal_default_c sigwinch)
    end;
    let rc = ref 0 in
    (try write_all Unix.stdout leave_seq
     with Unix.Unix_error _ -> rc := 6);
    (match s.saved with
     | Some orig ->
         s.saved <- None;
         (try Unix.tcsetattr Unix.stdin Unix.TCSAFLUSH orig
          with Unix.Unix_error _ -> rc := 6)
     | None -> ());
    !rc
  end

let flush s =
  try
    let buf = render_into s ~commit:true in
    let b = Buffer.to_bytes buf in
    let rec loop off =
      if off < Bytes.length b then begin
        let n = Unix.write Unix.stdout b off (Bytes.length b - off) in
        if n <= 0 then raise (Unix.Unix_error (Unix.EIO, "write", ""));
        loop (off + n)
      end
    in
    loop 0;
    0
  with Unix.Unix_error _ -> 6

(* ---- events ---- *)

type event = { kind : int; code : int; x : int; y : int;
               mods : int; button : int }

let no_event = { kind = 0; code = 0; x = 0; y = 0; mods = 0; button = 0 }
let eof_event = { no_event with kind = 4 }
let key_event code mods =
  { kind = 1; code; x = 0; y = 0; mods; button = 0 }

(* key codes: codepoint for printable/control keys, specials below *)
let key_up = 1001
let key_down = 1002
let key_right = 1003
let key_left = 1004
let key_home = 1005
let key_end = 1006
let key_pgup = 1007
let key_pgdn = 1008
let key_insert = 1009
let key_delete = 1010
let key_f1 = 1011 (* F1..F12 = 1011..1022 *)
let key_backtab = 1023

let feed s bytes =
  if String.length s.queue + String.length bytes > max_queue then 5
  else begin
    s.queue <- s.queue ^ bytes;
    0
  end

let consume s n =
  s.queue <- String.sub s.queue n (String.length s.queue - n)

(* Parse one event from the head of the queue.  Returns None when the
   queue holds only an incomplete escape sequence (caller may read
   more), Some ev otherwise (consuming its bytes). *)
let parse_queue s =
  let q = s.queue in
  let n = String.length q in
  if n = 0 then None
  else if q.[0] <> '\027' then begin
    let (cp, w) = utf8_decode q 0 in
    (* incomplete utf8 at queue tail: wait for more unless fed-only *)
    if w = 1 && Char.code q.[0] >= 0xC0 && n < 4
       && (let need = if Char.code q.[0] land 0xE0 = 0xC0 then 2
                      else if Char.code q.[0] land 0xF0 = 0xE0 then 3
                      else if Char.code q.[0] land 0xF8 = 0xF0 then 4
                      else 1 in
           n < need)
    then None
    else begin
      consume s w;
      let mods =
        if cp >= 1 && cp <= 26 && cp <> 9 && cp <> 13 then 4 else 0
      in
      Some (key_event cp mods)
    end
  end else if n = 1 then begin
    consume s 1;
    Some (key_event 27 0)
  end else if q.[1] = '[' then begin
    (* CSI: params 0x30-0x3F, intermediates 0x20-0x2F, final 0x40-0x7E *)
    let i = ref 2 in
    while !i < n && Char.code q.[!i] >= 0x30 && Char.code q.[!i] <= 0x3F do
      incr i
    done;
    let p_end = !i in
    while !i < n && Char.code q.[!i] >= 0x20 && Char.code q.[!i] <= 0x2F do
      incr i
    done;
    if !i >= n then None (* incomplete *)
    else begin
      let final = q.[!i] in
      let params = String.sub q 2 (p_end - 2) in
      consume s (!i + 1);
      let nums =
        if params = "" then []
        else
          List.map
            (fun p -> try int_of_string p with _ -> 0)
            (String.split_on_char ';'
               (if String.length params > 0 && params.[0] = '<'
                then String.sub params 1 (String.length params - 1)
                else params))
      in
      let nth k d = try List.nth nums k with _ -> d in
      let mod_of m = if m <= 1 then 0 else (m - 1) land 7 in
      if String.length params > 0 && params.[0] = '<'
         && (final = 'M' || final = 'm') then begin
        let b = nth 0 0 in
        let mods =
          (if b land 4 <> 0 then 1 else 0)
          lor (if b land 8 <> 0 then 2 else 0)
          lor (if b land 16 <> 0 then 4 else 0)
        in
        let button = if b land 64 <> 0 then 64 + (b land 1) else b land 3 in
        let code =
          if final = 'm' then 0 else if b land 32 <> 0 then 2 else 1
        in
        Some { kind = 2; code; x = max 0 (nth 1 1 - 1);
               y = max 0 (nth 2 1 - 1); mods; button }
      end else begin
        let mods = mod_of (nth 1 1) in
        let code =
          match final with
          | 'A' -> key_up | 'B' -> key_down | 'C' -> key_right
          | 'D' -> key_left | 'H' -> key_home | 'F' -> key_end
          | 'Z' -> key_backtab
          | '~' ->
              (match nth 0 0 with
               | 1 | 7 -> key_home | 2 -> key_insert | 3 -> key_delete
               | 4 | 8 -> key_end | 5 -> key_pgup | 6 -> key_pgdn
               | 11 -> key_f1 | 12 -> key_f1 + 1 | 13 -> key_f1 + 2
               | 14 -> key_f1 + 3 | 15 -> key_f1 + 4 | 17 -> key_f1 + 5
               | 18 -> key_f1 + 6 | 19 -> key_f1 + 7 | 20 -> key_f1 + 8
               | 21 -> key_f1 + 9 | 23 -> key_f1 + 10 | 24 -> key_f1 + 11
               | 200 -> -5 | 201 -> -6
               | _ -> 0)
          | _ -> 0
        in
        if final = 't' && nth 0 0 = 8 then
          if nth 1 0 <= 0 || nth 2 0 <= 0 then Some no_event
          else
            Some { no_event with kind = 3;
                   x = min max_cols (nth 2 0); y = min max_rows (nth 1 0) }
        else if code = 0 then Some no_event
        else if code < 0 then Some { no_event with kind = -code }
        else
          Some (key_event code
                  (if final = 'Z' then mods lor 1 else mods))
      end
    end
  end else if q.[1] = 'O' then begin
    if n < 3 then None
    else begin
      let final = q.[2] in
      consume s 3;
      let code =
        match final with
        | 'A' -> key_up | 'B' -> key_down | 'C' -> key_right
        | 'D' -> key_left | 'H' -> key_home | 'F' -> key_end
        | 'P' -> key_f1 | 'Q' -> key_f1 + 1 | 'R' -> key_f1 + 2
        | 'S' -> key_f1 + 3
        | _ -> 0
      in
      if code = 0 then Some no_event else Some (key_event code 0)
    end
  end else begin
    (* Alt + key *)
    let (cp, w) = utf8_decode q 1 in
    consume s (1 + w);
    Some (key_event cp 2)
  end

(* Poll one event: queued (fed or previously read) bytes first, then
   stdin with [timeout_ms] (-1 blocks).  Returns (status, event). *)
let resize_event s =
  let packed =
    let p = winsize_get_c 0 in
    if p > 0 && p land 0xFFFF > 0 && p lsr 16 > 0 then p
    else winsize_get_c 1
  in
  let (cols, rows) =
    if packed > 0 && packed land 0xFFFF > 0 && packed lsr 16 > 0 then
      (packed land 0xFFFF, packed lsr 16)
    else (s.cols, s.rows)
  in
  { no_event with kind = 3;
    x = min max_cols (max 1 cols); y = min max_rows (max 1 rows) }

let poll_event s timeout_ms =
  let deadline =
    if timeout_ms < 0 then None
    else Some (Unix.gettimeofday () +. float_of_int timeout_ms /. 1000.0)
  in
  let rec loop () =
    match parse_queue s with
    | Some ev -> (0, ev)
    | None ->
        if s.entered && signal_peek_c sigwinch <> 0 then
          (0, resize_event s)
        else begin
          let wait =
            match deadline with
            | None -> -1.0
            | Some d -> max 0.0 (d -. Unix.gettimeofday ())
          in
          if wait = 0.0 && deadline <> None then begin
            if String.length s.queue > 0 && s.queue.[0] = '\027' then begin
              consume s 1;
              (0, key_event 27 0)
            end else (0, no_event)
          end else
            try
              let (ready, _, _) = Unix.select [ Unix.stdin ] [] [] wait in
              if ready = [] then loop ()
              else begin
                let buf = Bytes.create 1024 in
                let got = Unix.read Unix.stdin buf 0 1024 in
                if got = 0 then (0, eof_event)
                else begin
                  s.queue <- s.queue ^ Bytes.sub_string buf 0 got;
                  loop ()
                end
              end
            with
            | Unix.Unix_error (Unix.EINTR, _, _) -> loop ()
            | Unix.Unix_error _ -> (6, no_event)
        end
  in
  loop ()
