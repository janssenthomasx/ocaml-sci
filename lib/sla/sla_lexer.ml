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
  | Dot | Ellipsis | Comma | Semicolon | Colon | Double_colon
  | L_paren | R_paren | L_brace | R_brace | L_bracket | R_bracket
  | Less_than | Greater_than | Arrow | Fat_arrow | Range
  | Question_mark | Question_question | Question_question_equal
  | Question_dot | At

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

let keywords =
  [ "struct"; "union"; "enum"; "trait"; "overload"; "dyn"; "impl";
    "mod"; "using"; "pub"; "extern"; "async"; "await"; "unsafe"; "as";
    "fn"; "if"; "else"; "match"; "switch"; "return"; "for"; "while";
    "break"; "continue"; "in"; "let"; "const"; "var"; "inline";
    "macro"; "mut"; "type"; "go"; "defer"; "select" ]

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
  | Question_dot -> "question_dot" | At -> "at"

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
}

let is_digit c = c >= '0' && c <= '9'
let is_alpha c = (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z')
let is_alnum c = is_alpha c || is_digit c
let is_hex c = is_digit c || (c >= 'a' && c <= 'f') || (c >= 'A' && c <= 'F')
let is_ident_start c = is_alpha c || c = '_'
let is_ident_char c = is_alnum c || c = '_'

let peek st = if st.i < st.len then Some st.src.[st.i] else None
let peek_at st k = if st.i + k < st.len then Some st.src.[st.i + k] else None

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

let skip_ws_and_comments st =
  let rec loop () =
    (match peek st with
     | Some (' ' | '\t' | '\n' | '\r') -> advance st; loop ()
     | Some '/' when peek_at st 1 = Some '/' ->
         while (match peek st with Some c -> c <> '\n' | None -> false) do
           advance st
         done;
         loop ()
     | _ -> ())
  in
  loop ()

let next_template st =
  mark_token_start st;
  let start = st.i in
  if peek st = Some '$' && peek_at st 1 = Some '{' then begin
    advance st; advance st;
    st.in_template <- false;
    st.interp_depth <- 1;
    make st Template_interp start
  end else if peek st = Some '`' then begin
    advance st;
    if st.tmpl_sp = 0 then make st Invalid start
    else begin
      st.tmpl_sp <- st.tmpl_sp - 1;
      st.interp_depth <- st.tmpl_stack.(st.tmpl_sp);
      st.in_template <- false;
      make st Template_end start
    end
  end else begin
    let rec scan () =
      match peek st with
      | None -> ()
      | Some '\\' -> advance st; advance st; scan ()
      | Some '`' -> ()
      | Some '$' when peek_at st 1 = Some '{' -> ()
      | Some _ -> advance st; scan ()
    in
    scan ();
    if st.i >= st.len then begin
      (* Unterminated template: one Invalid token, then leave
         template mode so the next token is Eof (otherwise
         [tokenize] would spin on Invalid forever). *)
      st.in_template <- false;
      make st Invalid start
    end else
      make st (Template_string (String.sub st.src start (st.i - start))) start
  end

let scan_number st start =
  (* st.i is just past the first digit *)
  if st.src.[start] = '0' && (peek st = Some 'x' || peek st = Some 'X') then begin
    advance st;
    let rec hex () =
      match peek st with
      | Some c when is_hex c -> advance st; hex ()
      | Some '_' when (match peek_at st 1 with Some c -> is_hex c | None -> false) ->
          advance st; hex ()
      | _ -> ()
    in
    hex ();
    while (match peek st with Some c -> is_alpha c | None -> false) do advance st done;
    while (match peek st with Some c -> is_digit c | None -> false) do advance st done;
    make st (Int_lit (String.sub st.src start (st.i - start))) start
  end else begin
    let is_float = ref false in
    let rec loop () =
      match peek st with
      | Some '.' ->
          if peek_at st 1 = Some '.' then ()
          else if (match peek_at st 1 with Some c -> is_digit c | None -> false) then begin
            is_float := true; advance st; loop ()
          end else ()
      | Some '_' ->
          if (match peek_at st 1 with Some c -> is_digit c | None -> false) then begin
            advance st; loop ()
          end else ()
      | Some ('e' | 'E') ->
          let exp = ref (st.i + 1) in
          (match peek_at st 1 with
           | Some ('+' | '-') -> exp := st.i + 2
           | _ -> ());
          let digits_start = !exp in
          while !exp < st.len && is_digit st.src.[!exp] do incr exp done;
          if !exp = digits_start then ()
          else begin
            while st.i < !exp do advance st done;
            is_float := true;
            loop ()
          end
      | Some c when is_digit c -> advance st; loop ()
      | _ -> ()
    in
    loop ();
    if not !is_float then
      while (match peek st with Some c -> is_alnum c | None -> false) do advance st done;
    let text = String.sub st.src start (st.i - start) in
    if !is_float then make st (Float_lit text) start
    else make st (Int_lit text) start
  end

let next st =
  if st.in_template then next_template st
  else begin
    skip_ws_and_comments st;
    mark_token_start st;
    let start = st.i in
    match peek st with
    | None -> make st Eof start
    | Some c ->
        advance st;
        let sym s = make st (Symbol s) start in
        let two s = advance st; sym s in
        (match c with
         | '@' -> sym At
         | '?' ->
             if peek st = Some '?' then begin
               if peek_at st 1 = Some '=' && peek_at st 2 <> Some '=' then begin
                 advance st; two Question_question_equal
               end else two Question_question
             end else if peek st = Some '.' &&
                         (match peek_at st 1 with Some d -> not (is_digit d) | None -> true)
             then two Question_dot
             else sym Question_mark
         | '+' -> if peek st = Some '=' then two Plus_equal else sym Plus
         | '-' ->
             if peek st = Some '>' then two Arrow
             else if peek st = Some '=' then two Minus_equal
             else sym Minus
         | '*' -> if peek st = Some '=' then two Asterisk_equal else sym Asterisk
         | '/' -> if peek st = Some '=' then two Slash_equal else sym Slash
         | '%' -> if peek st = Some '=' then two Percent_equal else sym Percent
         | '=' ->
             if peek st = Some '>' then two Fat_arrow
             else if peek st = Some '=' then two Equal_equal
             else sym Equal
         | '&' ->
             if peek st = Some '=' then two Ampersand_equal
             else if peek st = Some '&' then two Amp_amp
             else sym Ampersand
         | '^' -> sym Caret
         | '|' ->
             if peek st = Some '|' then two Pipe_pipe
             else if peek st = Some '=' then two Pipe_equal
             else sym Pipe
         | '!' -> if peek st = Some '=' then two Bang_equal else sym Bang
         | '.' ->
             if peek st = Some '.' && peek_at st 1 = Some '.' then begin
               advance st; two Ellipsis
             end else if peek st = Some '.' then two Range
             else sym Dot
         | ',' -> sym Comma
         | ';' -> sym Semicolon
         | ':' -> if peek st = Some ':' then two Double_colon else sym Colon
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
             if peek st = Some '<' then two Less_less
             else if peek st = Some '=' && peek_at st 1 = Some '>' then begin
               advance st; two Spaceship
             end else if peek st = Some '=' then two Less_equal
             else sym Less_than
         | '>' ->
             if peek st = Some '>' then two Greater_greater
             else if peek st = Some '=' then two Greater_equal
             else sym Greater_than
         | '"' ->
             let rec scan () =
               match peek st with
               | None -> ()
               | Some '"' -> advance st
               | Some '\\' -> advance st; advance st; scan ()
               | Some _ -> advance st; scan ()
             in
             scan ();
             if st.i > start + 1 && st.src.[st.i - 1] = '"' then
               make st (String_lit (String.sub st.src start (st.i - start))) start
             else make st Invalid start
         | '`' ->
             if st.tmpl_sp >= Array.length st.tmpl_stack then make st Invalid start
             else begin
               st.tmpl_stack.(st.tmpl_sp) <- st.interp_depth;
               st.tmpl_sp <- st.tmpl_sp + 1;
               st.interp_depth <- 0;
               st.in_template <- true;
               make st Template_start start
             end
         | c when is_ident_start c ->
             while (match peek st with Some ch -> is_ident_char ch | None -> false) do
               advance st
             done;
             let text = String.sub st.src start (st.i - start) in
             if List.mem text keywords then make st (Keyword text) start
             else make st (Ident text) start
         | c when is_digit c -> scan_number st start
         | _ -> make st Invalid start)
  end

let tokenize src =
  let st =
    { src; len = String.length src; i = 0; line = 1; line_start = 0;
      in_template = false; interp_depth = 0;
      tmpl_stack = Array.make 8 0; tmpl_sp = 0; tok_line = 1; tok_col = 1 }
  in
  let rec go acc =
    let tok = next st in
    if tok.kind = Eof then List.rev (tok :: acc) else go (tok :: acc)
  in
  go []
