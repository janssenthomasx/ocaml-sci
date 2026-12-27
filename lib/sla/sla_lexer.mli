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
  | String_lit of string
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

val tokenize : string -> token list
val tag_name : token -> string
val describe : token -> string
