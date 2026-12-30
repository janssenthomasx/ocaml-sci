(* SLA lexer: a token-for-token mirror of the referee SLA lexer's
   tag set (sa_plugin_sla src/lexer.zig), including its numeric
   separator and scientific-notation rules and the template-literal
   state machine.  Malformed input yields [Invalid] tokens (or a
   token split the parser then rejects), exactly as the referee
   does; this module never swallows a malformed exponent. *)

type symbol =
  | Plus | Plus_equal | Minus_equal | Asterisk_equal | Slash_equal
  | Percent_equal | Pipe_equal | Ampersand_equal
  | Minus | Asterisk | Slash | Percent
  | Equal | Equal_equal | Bang_equal | Less_equal | Greater_equal
  | Ampersand | Amp_amp | Caret | Bang | Pipe | Pipe_pipe
  | Less_less | Greater_greater | Spaceship
  | Caret_equal | Less_less_equal | Greater_greater_equal
  | Dot | Ellipsis | Comma | Semicolon | Colon | Double_colon
  | L_paren | R_paren | L_brace | R_brace | L_bracket | R_bracket
  | Less_than | Greater_than | Arrow | Fat_arrow | Range
  | Question_mark | Question_question | Question_question_equal
  | Question_dot | At | Hash | Dollar

type kind =
  | Eof
  | Invalid
  | Ident of string
  | Int_lit of string
  | Float_lit of string
  | String_lit of string (* raw lexeme, quotes included *)
  | Template_start
  | Template_string of string
  | Template_interp
  | Template_end
  | Keyword of string
  | Symbol of symbol

type token = {
  kind : kind;
  lexeme : string;
  span : Sla_error.span;
}

let symbol_name = function
  | Plus -> "plus" | Plus_equal -> "plus_equal"
  | Minus_equal -> "minus_equal" | Asterisk_equal -> "asterisk_equal"
  | Slash_equal -> "slash_equal" | Percent_equal -> "percent_equal"
  | Pipe_equal -> "pipe_equal" | Ampersand_equal -> "ampersand_equal"
  | Minus -> "minus" | Asterisk -> "asterisk" | Slash -> "slash"
  | Percent -> "percent" | Equal -> "equal" | Equal_equal -> "equal_equal"
  | Bang_equal -> "bang_equal" | Less_equal -> "less_equal"
  | Greater_equal -> "greater_equal" | Ampersand -> "ampersand"
  | Amp_amp -> "amp_amp" | Caret -> "caret" | Bang -> "bang"
  | Pipe -> "pipe" | Pipe_pipe -> "pipe_pipe" | Less_less -> "less_less"
  | Greater_greater -> "greater_greater" | Spaceship -> "spaceship"
  | Caret_equal -> "caret_equal" | Less_less_equal -> "less_less_equal"
  | Greater_greater_equal -> "greater_greater_equal"
  | Dot -> "dot" | Ellipsis -> "ellipsis" | Comma -> "comma" | Semicolon -> "semicolon"
  | Colon -> "colon" | Double_colon -> "double_colon"
  | L_paren -> "l_paren" | R_paren -> "r_paren" | L_brace -> "l_brace"
  | R_brace -> "r_brace" | L_bracket -> "l_bracket"
  | R_bracket -> "r_bracket" | Less_than -> "less_than"
  | Greater_than -> "greater_than" | Arrow -> "arrow"
  | Fat_arrow -> "fat_arrow" | Range -> "range"
  | Question_mark -> "question_mark"
  | Question_question -> "question_question"
  | Question_question_equal -> "question_question_equal"
  | Question_dot -> "question_dot" | At -> "at" | Hash -> "hash"
  | Dollar -> "dollar"

let tag_name tok =
  match tok.kind with
  | Eof -> "eof"
  | Invalid -> "invalid"
  | Ident _ -> "identifier"
  | Int_lit _ -> "int_literal"
  | Float_lit _ -> "float_literal"
  | String_lit _ -> "string_literal"
  | Template_start -> "template_start"
  | Template_string _ -> "template_string"
  | Template_interp -> "template_interp"
  | Template_end -> "template_end"
  | Keyword kw -> "keyword_" ^ kw
  | Symbol s -> symbol_name s

let describe tok =
  match tok.kind with
  | Eof -> "end of file"
  | Ident s -> "'" ^ s ^ "'"
  | Int_lit s | Float_lit s -> "'" ^ s ^ "'"
  | String_lit _ -> "string literal"
  | Keyword kw -> "'" ^ kw ^ "'"
  | _ -> "'" ^ tok.lexeme ^ "'"


(* BS cold-build: keyword dispatch by literal match (the old
   [List.mem] over 40 keywords string-compared per identifier)
   and interned symbol lexemes (the old [make] substring-copied
   every 1-3 char symbol lexeme).  Token kind/lexeme/span values
   are unchanged; only sharing/allocation differs. *)
let is_keyword = function
  | "struct" | "union" | "enum" | "trait" | "overload" | "dyn" | "impl"
  | "mod" | "using" | "pub" | "extern" | "async" | "await" | "unsafe"
  | "as" | "fn" | "if" | "else" | "match" | "switch" | "return" | "for"
  | "while" | "break" | "continue" | "in" | "let" | "const" | "var"
  | "inline" | "macro" | "mut" | "type" | "go" | "defer" | "select" -> true
  | _ -> false

let symbol_lexeme = function
  | Plus -> "+" | Plus_equal -> "+=" | Minus_equal -> "-="
  | Asterisk_equal -> "*=" | Slash_equal -> "/=" | Percent_equal -> "%="
  | Pipe_equal -> "|=" | Ampersand_equal -> "&="
  | Minus -> "-" | Asterisk -> "*" | Slash -> "/" | Percent -> "%"
  | Equal -> "=" | Equal_equal -> "==" | Bang_equal -> "!="
  | Less_equal -> "<=" | Greater_equal -> ">="
  | Ampersand -> "&" | Amp_amp -> "&&" | Caret -> "^" | Bang -> "!"
  | Pipe -> "|" | Pipe_pipe -> "||"
  | Less_less -> "<<" | Greater_greater -> ">>" | Spaceship -> "<=>"
  | Caret_equal -> "^=" | Less_less_equal -> "<<="
  | Greater_greater_equal -> ">>="
  | Dot -> "." | Ellipsis -> "..." | Comma -> "," | Semicolon -> ";"
  | Colon -> ":" | Double_colon -> "::"
  | L_paren -> "(" | R_paren -> ")" | L_brace -> "{" | R_brace -> "}"
  | L_bracket -> "[" | R_bracket -> "]"
  | Less_than -> "<" | Greater_than -> ">" | Arrow -> "->"
  | Fat_arrow -> "=>" | Range -> ".."
  | Question_mark -> "?" | Question_question -> "??"
  | Question_question_equal -> "??=" | Question_dot -> "?." | At -> "@" | Hash -> "#" | Dollar -> "$"

type state = {
  src : string;
  len : int;
  mutable i : int;
  mutable line : int;
  mutable line_start : int;
  mutable in_template : bool;
  mutable interp_depth : int;
  tmpl_stack : int array;
  mutable tmpl_sp : int;
  mutable tok_line : int;
  mutable tok_col : int;
  (* [@import] token-path context: 0 normal, 1 saw [@],
     2 saw [@import] (a token path may start), 3 inside a
     token path.  In state 3 a [/*] is the glob path
     segment ([@import sa_std/*.sla;]), not a block comment
     opener; the R5-C nested block comments otherwise
     swallow the rest of the file and the loader only ever
     sees the truncated [sa_std] prefix. *)
  mutable import_path : int;
}

let is_digit c = c >= '0' && c <= '9'
let is_alpha c = (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z')
let is_alnum c = is_alpha c || is_digit c
let is_hex c = is_digit c || (c >= 'a' && c <= 'f') || (c >= 'A' && c <= 'F')
let is_ident_start c = is_alpha c || c = '_'
let is_ident_char c = is_alnum c || c = '_'

(* Char-code peeks with -1 at EOF: the old [peek]/[peek_at]
   returned [Some c], allocating a box per character examined
   (whitespace, identifier and number scans peek per char). *)
let peek_code st = if st.i < st.len then Char.code st.src.[st.i] else -1

let peek_at_code st k =
  if st.i + k < st.len then Char.code st.src.[st.i + k] else -1

let advance st =
  if st.i < st.len then begin
    if st.src.[st.i] = '\n' then begin
      st.line <- st.line + 1;
      st.line_start <- st.i + 1
    end;
    st.i <- st.i + 1
  end

let span_of st start stop =
  { Sla_error.start; stop; line = st.tok_line; col = st.tok_col }

let mark_token_start st =
  st.tok_line <- st.line;
  st.tok_col <- st.i - st.line_start + 1

let make st kind start =
  { kind; lexeme = String.sub st.src start (st.i - start);
    span = span_of st start st.i }

(* [make] with a lexeme the caller already materialised (the
   identifier/number/string text) or an interned constant
   (symbols, template markers, EOF): the old path substring-
   copied the same slice a second time for [lexeme]. *)
let make_lexeme st kind lexeme start =
  { kind; lexeme; span = span_of st start st.i }

let sym_token st s start = make_lexeme st (Symbol s) (symbol_lexeme s) start

let skip_ws_and_comments st =
  let src = st.src and len = st.len in
  let rec loop i line line_start =
    if i >= len then (i, line, line_start)
    else
      match src.[i] with
      | ' ' | '\t' | '\r' -> loop (i + 1) line line_start
      | '\n' -> loop (i + 1) (line + 1) (i + 1)
      | '/' when i + 1 < len && src.[i + 1] = '/' ->
          let rec comment j =
            if j < len && src.[j] <> '\n' then comment (j + 1) else j
          in
          loop (comment i) line line_start
      | '/' when i + 1 < len && src.[i + 1] = '*'
                 && st.import_path <> 3 ->
          (* slabob R5-C: nested block comments (bob match
             arms carry [/* all */] labels); an unterminated
             comment runs to EOF and the parser then reports
             the missing construct.  Inside an [@import]
             token path the [/*] is a glob segment instead
             (see [import_path] in the lexer state). *)
          let rec comment j depth line line_start =
            if j >= len then (j, line, line_start)
            else if src.[j] = '\n' then
              comment (j + 1) depth (line + 1) (j + 1)
            else if
              j + 1 < len && src.[j] = '/' && src.[j + 1] = '*'
            then comment (j + 2) (depth + 1) line line_start
            else if
              j + 1 < len && src.[j] = '*' && src.[j + 1] = '/'
            then
              if depth = 1 then (j + 2, line, line_start)
              else comment (j + 2) (depth - 1) line line_start
            else comment (j + 1) depth line line_start
          in
          let (j, line, line_start) = comment (i + 2) 1 line line_start in
          loop j line line_start
      | _ -> (i, line, line_start)
  in
  let (i, line, line_start) = loop st.i st.line st.line_start in
  st.i <- i; st.line <- line; st.line_start <- line_start

let next_template st =
  mark_token_start st;
  let start = st.i in
  if peek_code st = Char.code '$' && peek_at_code st 1 = Char.code '{' then begin
    advance st; advance st;
    st.in_template <- false;
    st.interp_depth <- 1;
    make_lexeme st Template_interp "${" start
  end else if peek_code st = Char.code '`' then begin
    advance st;
    if st.tmpl_sp = 0 then make st Invalid start
    else begin
      st.tmpl_sp <- st.tmpl_sp - 1;
      st.interp_depth <- st.tmpl_stack.(st.tmpl_sp);
      st.in_template <- false;
      make_lexeme st Template_end "`" start
    end
  end else begin
    let rec scan () =
      match peek_code st with
      | -1 -> ()
      | 92 (* backslash *) -> advance st; advance st; scan ()
      | 96 (* backtick *) -> ()
      | 36 (* $ *) when peek_at_code st 1 = Char.code '{' -> ()
      | _ -> advance st; scan ()
    in
    scan ();
    if st.i >= st.len then begin
      (* Unterminated template: one Invalid token, then leave
         template mode so the next token is Eof (otherwise
         [tokenize] would spin on Invalid forever). *)
      st.in_template <- false;
      make st Invalid start
    end else
      let text = String.sub st.src start (st.i - start) in
      make_lexeme st (Template_string text) text start
  end

let scan_number st start =
  (* st.i is just past the first digit *)
  let src = st.src and len = st.len in
  if src.[start] = '0'
     && (peek_code st = Char.code 'x' || peek_code st = Char.code 'X') then begin
    st.i <- st.i + 1;
    let rec hex i =
      if i < len && is_hex src.[i] then hex (i + 1)
      else if i + 1 < len && src.[i] = '_' && is_hex src.[i + 1]
      then hex (i + 1)
      else i
    in
    let rec alpha i =
      if i < len && is_alpha src.[i] then alpha (i + 1) else i
    in
    let rec digits i =
      if i < len && is_digit src.[i] then digits (i + 1) else i
    in
    st.i <- digits (alpha (hex st.i));
    let text = String.sub src start (st.i - start) in
    make_lexeme st (Int_lit text) text start
  end else begin
    (* [is_float] rides the recursion instead of a ref cell *)
    let rec loop i is_float =
      if i >= len then (i, is_float)
      else
        match src.[i] with
        | '.' ->
            if i + 1 < len && src.[i + 1] = '.' then (i, is_float)
            else if i + 1 < len && is_digit src.[i + 1]
            then loop (i + 1) true
            else (i, is_float)
        | '_' ->
            if i + 1 < len && is_digit src.[i + 1]
            then loop (i + 1) is_float
            else (i, is_float)
        | 'e' | 'E' ->
            let exp0 =
              if i + 1 < len && (src.[i + 1] = '+' || src.[i + 1] = '-')
              then i + 2 else i + 1
            in
            let rec digits j =
              if j < len && is_digit src.[j] then digits (j + 1) else j
            in
            let exp = digits exp0 in
            if exp = exp0 then (i, is_float)
            else loop exp true
        | c when is_digit c -> loop (i + 1) is_float
        | _ -> (i, is_float)
    in
    let (i, is_float) = loop st.i false in
    (* slabob R6/r9h: float suffix [0.0f64] / [1f32]
       (csg.rt) stays in the lexeme text so the parser can
       type the literal [f32]/[f64]; dropping it bound
       generic [filled<T>(n, 0.0f32)] to [T = f64]. *)
    let (i, is_float) =
      if i + 3 <= len
         && (String.sub src i 3 = "f32"
             || String.sub src i 3 = "f64")
         && (i + 3 = len || not (is_alnum src.[i + 3]))
      then (i + 3, true)
      else (i, is_float)
    in
    let (i, text_end) =
      if is_float then (i, i)
      else
        let rec alnum j =
          if j < len && is_alnum src.[j] then alnum (j + 1) else j
        in
        let j = alnum i in
        (j, j)
    in
    st.i <- i;
    let text = String.sub src start (text_end - start) in
    if is_float then make_lexeme st (Float_lit text) text start
    else make_lexeme st (Int_lit text) text start
  end

(* slabob P0-G (2026-12-27): Rattle/Rust char and byte
   literals ['{'] / ['\n'] / [b'.'] / [b"..."] lex as integer
   (codepoint) / string literals.  Previously every one was
   an [Invalid] token (or split into brace tokens inside a
   macro invocation, unbalancing it); lifetimes ['a] keep
   their identifier reading because a char literal requires
   the closing quote. *)
let scan_char_literal src len i =
  (* [i] is just past the opening quote; returns
     (codepoint, index past the closing quote) or [None]. *)
  let hex_val c =
    if c >= '0' && c <= '9' then Char.code c - Char.code '0'
    else if c >= 'a' && c <= 'f' then Char.code c - Char.code 'a' + 10
    else if c >= 'A' && c <= 'F' then Char.code c - Char.code 'A' + 10
    else -1
  in
  let close code j =
    if j < len && src.[j] = '\'' then Some (code, j + 1) else None
  in
  if i >= len then None
  else if src.[i] = '\\' then
    if i + 1 >= len then None
    else
      (match src.[i + 1] with
       | 'n' -> close 10 (i + 2)
       | 'r' -> close 13 (i + 2)
       | 't' -> close 9 (i + 2)
       | '0' -> close 0 (i + 2)
       | '\\' -> close 92 (i + 2)
       | '\'' -> close 39 (i + 2)
       | '"' -> close 34 (i + 2)
       | 'x' when i + 3 < len ->
           let hi = hex_val src.[i + 2] and lo = hex_val src.[i + 3] in
           if hi < 0 || lo < 0 then None
           else close ((hi * 16) + lo) (i + 4)
       | 'u' when i + 2 < len && src.[i + 2] = '{' ->
           let rec go j acc ndig =
             if j < len && hex_val src.[j] >= 0 then
               go (j + 1) ((acc * 16) + hex_val src.[j]) (ndig + 1)
             else if j < len && src.[j] = '}' && ndig > 0 then
               close acc (j + 1)
             else None
           in
           go (i + 3) 0 0
       | _ -> None)
  else if src.[i] = '\'' || src.[i] = '\n' then None
  else
    (* one UTF-8 codepoint *)
    let b0 = Char.code src.[i] in
    let cont j =
      if j < len then
        let b = Char.code src.[j] in
        if b land 0xc0 = 0x80 then b land 0x3f else -1
      else -1
    in
    if b0 < 0x80 then close b0 (i + 1)
    else if b0 land 0xe0 = 0xc0 then
      let c1 = cont (i + 1) in
      if c1 < 0 then None else close (((b0 land 0x1f) lsl 6) lor c1) (i + 2)
    else if b0 land 0xf0 = 0xe0 then
      let c1 = cont (i + 1) and c2 = cont (i + 2) in
      if c1 < 0 || c2 < 0 then None
      else close (((b0 land 0x0f) lsl 12) lor (c1 lsl 6) lor c2) (i + 3)
    else if b0 land 0xf8 = 0xf0 then
      let c1 = cont (i + 1) and c2 = cont (i + 2) and c3 = cont (i + 3) in
      if c1 < 0 || c2 < 0 || c3 < 0 then None
      else
        close
          (((b0 land 0x07) lsl 18) lor (c1 lsl 12) lor (c2 lsl 6) lor c3)
          (i + 4)
    else None

let next_raw st =
  if st.in_template then next_template st
  else begin
    skip_ws_and_comments st;
    mark_token_start st;
    let start = st.i in
    if st.i >= st.len then make_lexeme st Eof "" start
    else begin
      let c = st.src.[st.i] in
      advance st;
      let sym s = sym_token st s start in
      let two s = advance st; sym s in
      (match c with
       | '\'' ->
           (* slabob P0-B/P0-G: a lifetime ['a] / ['static]
              lexes as an identifier carrying its quote, so
              the parser can accept-and-drop lifetimes (they
              are not modelled; borrow checking stays the
              frontend's place rules); a closed char literal
              ['a'] / ['{'] / ['\n'] lexes as its codepoint
              integer literal. *)
           let src = st.src and len = st.len in
           (match scan_char_literal src len st.i with
            | Some (code, stop) ->
                st.i <- stop;
                let text = String.sub src start (stop - start) in
                (* slabob bob-feed: tag the codepoint so the
                   parser can type it [char] (U32) in rattle
                   compat; a bare integer lost the type and
                   ['\n'.put_to(..)] could not dispatch. *)
                make_lexeme st
                  (Int_lit (string_of_int code ^ "char")) text
                  start
            | None ->
                if peek_code st >= 0
                   && is_ident_start (Char.chr (peek_code st))
                then begin
                  let rec scan i =
                    if i < len && is_ident_char src.[i] then
                      scan (i + 1)
                    else i
                  in
                  let stop = scan st.i in
                  st.i <- stop;
                  let text = String.sub src start (stop - start) in
                  make_lexeme st (Ident text) text start
                end else make st Invalid start)
       | '@' -> sym At
       | '$' -> sym Dollar
       | '#' -> sym Hash
       | '?' ->
           if peek_code st = Char.code '?' then begin
             if peek_at_code st 1 = Char.code '='
                && peek_at_code st 2 <> Char.code '=' then begin
               advance st; two Question_question_equal
             end else two Question_question
           end else if peek_code st = Char.code '.'
                       && (let d = peek_at_code st 1 in
                           d < 0 || not (is_digit (Char.chr d)))
           then two Question_dot
           else sym Question_mark
       | '+' -> if peek_code st = Char.code '=' then two Plus_equal else sym Plus
       | '-' ->
           if peek_code st = Char.code '>' then two Arrow
           else if peek_code st = Char.code '=' then two Minus_equal
           else sym Minus
       | '*' -> if peek_code st = Char.code '=' then two Asterisk_equal else sym Asterisk
       | '/' -> if peek_code st = Char.code '=' then two Slash_equal else sym Slash
       | '%' -> if peek_code st = Char.code '=' then two Percent_equal else sym Percent
       | '=' ->
           if peek_code st = Char.code '>' then two Fat_arrow
           else if peek_code st = Char.code '=' then two Equal_equal
           else sym Equal
       | '&' ->
           if peek_code st = Char.code '=' then two Ampersand_equal
           else if peek_code st = Char.code '&' then two Amp_amp
           else sym Ampersand
       | '^' -> if peek_code st = Char.code '=' then two Caret_equal else sym Caret
       | '|' ->
           if peek_code st = Char.code '|' then two Pipe_pipe
           else if peek_code st = Char.code '=' then two Pipe_equal
           else sym Pipe
       | '!' -> if peek_code st = Char.code '=' then two Bang_equal else sym Bang
       | '.' ->
           if peek_code st = Char.code '.' && peek_at_code st 1 = Char.code '.' then begin
             advance st; two Ellipsis
           end else if peek_code st = Char.code '.' then two Range
           else sym Dot
       | ',' -> sym Comma
       | ';' -> sym Semicolon
       | ':' -> if peek_code st = Char.code ':' then two Double_colon else sym Colon
       | '(' -> sym L_paren
       | ')' -> sym R_paren
       | '{' ->
           if st.interp_depth > 0 then st.interp_depth <- st.interp_depth + 1;
           sym L_brace
       | '}' ->
           if st.interp_depth > 0 then begin
             st.interp_depth <- st.interp_depth - 1;
             if st.interp_depth = 0 then st.in_template <- true
           end;
           sym R_brace
       | '[' -> sym L_bracket
       | ']' -> sym R_bracket
       | '<' ->
           if peek_code st = Char.code '<' && peek_at_code st 1 = Char.code '=' then begin
             advance st; two Less_less_equal
           end else if peek_code st = Char.code '<' then two Less_less
           else if peek_code st = Char.code '=' && peek_at_code st 1 = Char.code '>' then begin
             advance st; two Spaceship
           end else if peek_code st = Char.code '=' then two Less_equal
           else sym Less_than
       | '>' ->
           if peek_code st = Char.code '>' && peek_at_code st 1 = Char.code '=' then begin
             advance st; two Greater_greater_equal
           end else if peek_code st = Char.code '>' then two Greater_greater
           else if peek_code st = Char.code '=' then two Greater_equal
           else sym Greater_than
       | '"' ->
           let rec scan () =
             match peek_code st with
             | -1 -> ()
             | 34 (* quote *) -> advance st
             | 92 (* backslash *) -> advance st; advance st; scan ()
             | _ -> advance st; scan ()
           in
           scan ();
           if st.i > start + 1 && st.src.[st.i - 1] = '"' then
             let text = String.sub st.src start (st.i - start) in
             make_lexeme st (String_lit text) text start
           else make st Invalid start
       | '`' ->
           if st.tmpl_sp >= Array.length st.tmpl_stack then make st Invalid start
           else begin
             st.tmpl_stack.(st.tmpl_sp) <- st.interp_depth;
             st.tmpl_sp <- st.tmpl_sp + 1;
             st.interp_depth <- 0;
             st.in_template <- true;
             make_lexeme st Template_start "`" start
           end
       | c when is_ident_start c ->
           let src = st.src and len = st.len in
           let rec scan i =
             if i < len && is_ident_char src.[i] then scan (i + 1) else i
           in
           let stop = scan st.i in
           (* slabob P0-G: byte literals [b'x'] / [b"..."] (the
              [b] prefix is never a valid juxtaposition after an
              identifier, so this cannot steal a variable). *)
           (* demo-96: raw strings [r"..."] / [r#"..."#] (and
              byte-raw [br#"..."#]); the prefix is never a
              valid juxtaposition after an identifier, so this
              cannot steal a variable.  Content is re-quoted
              with escapes as an ordinary string literal. *)
           let raw_prefix =
             if stop = start + 1 && c = 'r' then Some stop
             else if stop = start + 2 && c = 'b' && src.[start + 1] = 'r'
             then Some stop
             else None
           in
           let raw_scan () =
             match raw_prefix with
             | None -> None
             | Some q0 ->
                 let rec hashes i =
                   if i < len && src.[i] = '#' then hashes (i + 1)
                   else i
                 in
                 let q = hashes q0 in
                 if q >= len || src.[q] <> '"' then None
                 else
                   let nh = q - q0 in
                   let rec find i =
                     if i >= len then None
                     else if src.[i] = '"' then
                       let rec ok j k =
                         k = 0 || (j < len && src.[j] = '#'
                                   && ok (j + 1) (k - 1))
                       in
                       if ok (i + 1) nh then Some (i, i + 1 + nh)
                       else find (i + 1)
                     else find (i + 1)
                   in
                   (match find (q + 1) with
                    | None -> None
                    | Some (content_end, stop') ->
                        let content =
                          String.sub src (q + 1) (content_end - q - 1)
                        in
                        let buf = Buffer.create (String.length content + 2) in
                        Buffer.add_char buf '"';
                        String.iter
                          (fun ch ->
                            match ch with
                            | '"' -> Buffer.add_string buf "\\\""
                            | '\\' -> Buffer.add_string buf "\\\\"
                            | '\n' -> Buffer.add_string buf "\\n"
                            | '\r' -> Buffer.add_string buf "\\r"
                            | '\t' -> Buffer.add_string buf "\\t"
                            | _ -> Buffer.add_char buf ch)
                          content;
                        Buffer.add_char buf '"';
                        Some (Buffer.contents buf, stop'))
           in
           (match raw_scan () with
            | Some (text, stop') ->
                st.i <- stop';
                make_lexeme st (String_lit text)
                  (String.sub src start (stop' - start)) start
            | None ->
           if stop = start + 1 && c = 'b' && stop < len
              && src.[stop] = '\''
           then
             (match scan_char_literal src len (stop + 1) with
              | Some (code, stop') when code < 256 ->
                  st.i <- stop';
                  let text = String.sub src start (stop' - start) in
                  make_lexeme st
                    (Int_lit (string_of_int code ^ "byte")) text
                    start
              | _ -> make st Invalid start)
           else if stop = start + 1 && c = 'b' && stop < len
                   && src.[stop] = '"'
           then begin
             st.i <- stop + 1;
             let rec scan_str () =
               match peek_code st with
               | -1 -> ()
               | 34 -> advance st
               | 92 -> advance st; advance st; scan_str ()
               | _ -> advance st; scan_str ()
             in
             scan_str ();
             if st.i >= stop + 2 && st.src.[st.i - 1] = '"' then
               let text = String.sub src (stop) (st.i - stop) in
               make_lexeme st (String_lit text) text start
             else make st Invalid start
           end else begin
             st.i <- stop;
             let text = String.sub src start (st.i - start) in
             if is_keyword text then
               make_lexeme st (Keyword text) text start
             else make_lexeme st (Ident text) text start
           end)
       | c when is_digit c -> scan_number st start
       | _ -> make st Invalid start)
    end
  end

(* Advance the [@import] token-path context (see the state
   field): [@] then [import] arms it, path tokens
   (identifier / [*] / [/] / [.] / [..] / [-] / [::], the
   parser's collect set) keep it, anything else (the quoted
   path, the closing [;], a following declaration) disarms
   it. *)
let next st =
  let tok = next_raw st in
  let is_path_token =
    match tok.kind with
    | Ident _ -> true
    | Symbol (Asterisk | Slash | Dot | Range | Minus | Double_colon) ->
        true
    | _ -> false
  in
  st.import_path <-
    (match (st.import_path, tok.kind) with
     | _, Symbol At -> 1
     | 1, Ident "import" -> 2
     | (2 | 3), _ when is_path_token -> 3
     | _ -> 0);
  tok

let tokenize src =
  let st =
    { src; len = String.length src; i = 0; line = 1; line_start = 0;
      in_template = false; interp_depth = 0;
      tmpl_stack = Array.make 8 0; tmpl_sp = 0; tok_line = 1; tok_col = 1;
      import_path = 0 }
  in
  let rec go acc =
    let tok = next st in
    if tok.kind = Eof then List.rev (tok :: acc) else go (tok :: acc)
  in
  go []
