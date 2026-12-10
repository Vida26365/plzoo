{
  open Parser
  open Lexing
}

let var = ['_' 'a'-'z' 'A'-'Z'] ['_' 'a'-'z' 'A'-'Z' '0'-'9']*

rule token = parse
  |  '#' [^'\n']*    { token lexbuf }
  | '\\' [' ' '\t']* '\r'? '\n'        { Lexing.new_line lexbuf; token lexbuf }
  | '\r'? '\n'      { Lexing.new_line lexbuf; NEWLINE }
  | [' ' '\t']      { token lexbuf }
  | ['0'-'9']+ { INT (int_of_string(lexeme lexbuf)) }

  | "true"          { TRUE }
  | "false"         { FALSE }

  | "Int"           { TYPE_INT }
  | "Bool"          { TYPE_BOOL }
  | "Array"           { TYPE_ARR }

  | "fst"           { FST }
  | "snd"           { SND }

  | "let"           { LET }
  | "rec"           { REC }
  | "to"            { TO }
  | "from"          { FROM }
  | "in"            { IN }

  | "kill"          { KILL }
  | "give"           { GIVE }

  | "case"          { CASE }
  | "of"            { OF }
  | "split"         { SPLIT }
  (* | "with"          { WITH } *)
  | "inl"           { INL }
  | "inr"           { INR }

  | "fun"           { FUN }

  | "if"            { IF }
  | "then"          { THEN }
  | "else"          { ELSE }

  | "make"          { MAKE }
  | "init"          { INIT }
  | "length"        { LENGTH }
  | "lookup"        { LOOKUP }
  | "modify"        { MODIFY }
  | "update"        { UPDATE }
  | "get"           { GET }


  | "!"             { BANG }
  | '^'             { CARET }

  | '%'             { MOD }
  | '&'             { AMP }
  | '('             { LPAREN }
  | ')'             { RPAREN }
  | '*'             { TIMES }
  | '+'             { PLUS }
  | ','             { COMMA }
  | "-o"            { LOLLI }
  | "->"            { ARROW }
  | '-'             { MINUS }
  | '/'             { DIVIDE }
  | '<'             { LESS }
  | '='             { EQUAL }
  | '|'             { ALTERNATIVE }
  | ':'             { COLON }
  (* | ';'             { SEMICOLON } *)
  | '['             { LBRACKET } 
  | ']'             { RBRACKET }
  | var             { VAR (lexeme lexbuf) }
  | eof             { EOF }

