{
  (* prélude du fichier *)
  open Parser
          
} 

(* définitions d'expressions régulières *)

(* J'ai laisse tres peu de possibilites pour le moment *)
let chiffre = ['0'-'9']
let nombre = chiffre+

let lettre = ['a'-'z']
let variable = lettre['a' - 'z' 'A'-'Z' '0'-'9' '\'' '_']* | ['_']

rule token = parse    (* la "fonction" aussi s'appelle token .. *)
  | [' ' '\t']      { token lexbuf }    (* on saute les blancs et les tabulations *)
 	     	   	           (* en faisant cet appel récursif à "token" *)
  | '\n'            { EOL }   (*EndOfLine ; à noter que la fin de fichier se note "eof" *)
  | "begin"         { BEGIN }
  | "end"           { END }
  | "if"            { IF }
  | "then"          { THEN }
  | "else"          { ELSE }
  | "&&"            { AND }
  | "||"            { OR }
  | "true"          { BOOL true }
  | "false"         { BOOL false }
  | "not"           { NEG }
  | "<="            { INF }
  | "<"             { INF_STRICT }
  | ">="            { SUP }
  | ">"             { SUP_STRICT }
  | "<>"            { DIFF }
  | "prInt"         { PRINT }
  | "let"           { LET }
  | "in"            { IN }
  | "="             { EQUAL }
  | "fun"           { FUN }
  | "function"      { FUN_MATCH }
  | "->"            { RARROW }
  | "ref"           { REF }
  | ":="            { REF_ALLOC }
  | ";"             { SEMICOLON }
  | ","             { COMMA }
  | "!"             { EXCLAMATION_POINT }
  | "rec"           { REC }

  | ";;"            { IN_VIRGULE }
  | "try"           { TRY }
  | "match"         { MATCH }
  | "with"          { WITH }
  | "raise"         { RAISE }
  | "E"             { E }
  | "|"             { CASE }
  | "::"            { CONS }


  |'['              { LBRACKET }
  | ']'             { RBRACKET }
  | '+'             { PLUS }
  | '*'             { TIMES }
  | '/'             { DIVISION }
  | '-'             { MINUS }
  | '('             { LPAREN }
  | ')'             { RPAREN }
  
  | eof             { EOF }
  | nombre as s     { INT (int_of_string s) }
  | variable as x   { VAR x }
