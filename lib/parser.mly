%{
(* --- PARTIE 1, préambule : ici du code Caml --- *)

open Expr
exception Not_an_exception

%}
 
/* PARTIE 2, on liste les lexèmes (lien avec le fichier lexer.mll) ******* */                                   
%token <int> INT       /* le lexème INT a un attribut entier */
%token <string> VAR
%token <bool> BOOL
%token PLUS TIMES MINUS DIVISION
%token LPAREN RPAREN BEGIN END 
%token EOL             /* retour à la ligne */
%token EOF
%token IF THEN ELSE
%token AND OR NEG
%token INF INF_STRICT SUP SUP_STRICT DIFF
%token PRINT
%token LET EQUAL IN IN_VIRGULE
%token FUN
%token FUN_MATCH
%token RARROW
%token REF 
%token REF_ALLOC
%token COMMA
%token EXCLAMATION_POINT
%token SEMICOLON
%token REC


%token TRY WITH RAISE E CASE 
%token MATCH CONS LBRACKET RBRACKET 



// /* PARTIE 3, on donne les associativités ********************************* */   
//Plus on est bas, plus on est prioritaire

%nonassoc IN IN_VIRGULE
%nonassoc RARROW

%right SEMICOLON 
%right RBRACKET

%nonassoc REF_ALLOC

%nonassoc ELSE
%right COMMA

%left AND OR
%nonassoc INF SUP INF_STRICT SUP_STRICT DIFF EQUAL
%left NEG  

%right CONS

%left CASE 

%left PLUS MINUS
%left TIMES DIVISION

%right EOL

/* PARTIE 4, le point d'entrée ******************************************* */
		    
%start main             /* "start" signale le point d'entrée du parser: */

%type <Expr.expr> main     /* on _doit_ donner le type associé au point d'entrée "main" */

/* PARTIE 5 : la grammaire, enfin ! ************************************** */                                                         
%%

main:                    
  | e=expression EOF                                        { e }

/* regles de grammaire pour les expressions*/                                                                                
expression:			   

  | EOL e=expression                                        { e }
  | e=expression EOL                                        { e }
  | e1=expression SEMICOLON e2=expression                   { Let_in(Var_m ("_"), e1, e2, false) }

  /*operateurs binaires*/
  | e1=expression TIMES e2=expression                       { Binary_op(Mul,e1,e2) }
  | e1=expression DIVISION e2=expression                    { Binary_op(Div,e1,e2) }
  | e1=expression PLUS e2=expression                        { Binary_op(Add,e1,e2) }
  | e1=expression MINUS e2=expression                       { Binary_op(Min,e1,e2) }
  | e1=expression OR e2=expression                          { Binary_op(Or,e2,e1) }
  | e1=expression AND e2=expression                         { Binary_op(And,e2,e1) }

  | e1=expression INF e2=expression                         { Binary_op(Inf,e1,e2) }
  | e1=expression INF_STRICT e2=expression                  { Binary_op(Inf_strict,e1,e2) }
  | e1=expression SUP e2=expression                         { Binary_op(Sup,e1,e2) }
  | e1=expression SUP_STRICT e2=expression                  { Binary_op(Sup_strict,e1,e2) }
  | e1=expression DIFF e2=expression                        { Binary_op(Diff,e1,e2) }
  | e1=expression EQUAL e2=expression                       { Binary_op(Equal,e1,e2) }

  /*operateurs unaires*/ 
  | NEG e=expression                                        { Neg(e) }
  | MINUS e=expression                                      { Binary_op(Min, VI 0, e) }

  | IF e1=expression THEN e2=expression ELSE e3=expression  { If_then_else(e1,e2,e3) }

  /*Les LET ... IN ... */
  | LET x=motif EQUAL e1=expression IN e2=expression          { Let_in(x, e1, e2, false) }
  | LET f=VAR l=var_list_equal IN e2=expression             { Let_in(Var_m (f), l, e2, false) }
  | LET REC f=VAR l=var_list_equal IN e2=expression         { Let_in_rec(f, l, e2, false) }
  | LET REC x=VAR EQUAL e1=expression IN e2=expression      { Let_in_rec(x, e1, e2, false) }

  | LET x=motif EQUAL e1=expression IN_VIRGULE e2=expression          { Let_in(x, e1, e2, true) }
  | LET f=VAR l=var_list_equal IN_VIRGULE e2=expression             { Let_in(Var_m (f), l, e2, true) }
  | LET REC f=VAR l=var_list_equal IN_VIRGULE e2=expression         { Let_in_rec(f, l, e2, true ) }
  | LET REC x=VAR EQUAL e1=expression IN_VIRGULE e2=expression      { Let_in_rec(x, e1, e2, true) }


  | sexpr REF_ALLOC e1=expression                           { Ref_alloc($1, e1) }
  | REF sexpr REF_ALLOC expression                          { Ref_alloc(Ref($2), $4) }

  | PRINT e=sexpr                                      { PrInt(e) }
  | FUN l=var_list_arrow                                    { l }
  | FUN_MATCH first_case                                   { let c = gensym() in Fun(Var_m(c), Match_with(Var(c), $2)) }

  | e1=expression COMMA e2=expression                       { 
                                                                match e2 with  
                                                                |Tuple(a,b,c,bl) when bl =true -> Tuple(e1,a,b::c,true)
                                                                |_ -> Tuple(e1,e2,[],true)  
                                                            }
  | a=applic                                                { a }
  | REF e1=sexpr                                            { Ref(e1) }

  | TRY e1=expression WITH e2=except RARROW e3=expression           { match e2 with 
                                                                        | Unraised_Exception_m (x) -> Try_with(e1, x, e3) 
                                                                        | _ -> raise Not_an_exception }
  | TRY e1=expression WITH CASE e2=except RARROW e3=expression      { match e2 with 
                                                                        | Unraised_Exception_m (x) -> Try_with(e1, x, e3) 
                                                                        | _ -> raise Not_an_exception }
  | RAISE e=sexpr                                                     { Raise(e) }
  | E x=sexpr                                                {Unraised_Exception(x)}

  | MATCH expression WITH first_case                             { Match_with($2, $4) }
  | expression CONS expression                              { match $3 with
                                                              | List l -> List ($1::l) 
                                                              | _ -> List ($1::$3::[Var "$"])
                                                            }

listes: 
  | RBRACKET                                                { List [] }
  | expression RBRACKET                                     { List [$1] }
  | expression SEMICOLON listes                             { match $3 with 
                                                              | List l -> List ($1::l)
                                                              | _ -> failwith ""
                                                            }

motif_listes:
  | RBRACKET                                                { List_m [] }
  | motif RBRACKET                                          { List_m [$1] }
  | motif SEMICOLON motif_listes                            { match $3 with 
                                                              | List_m l -> List_m ($1::l)
                                                              | _ -> failwith ""
                                                            }

first_case:
 | EOL first_case                                            { $2 }
 | motif RARROW expression cases                             { ($1,$3)::$4 }
 | motif RARROW expression                                   { [($1,$3)] }
 | cases                                                     { $1 }

cases:
 | CASE motif RARROW expression                              { [($2,$4)] }
 | CASE motif RARROW expression cases                        { ($2,$4)::$5 }

motif:
  | i=INT                                                   { VI_m i }
  | b=BOOL                                                  { VB_m b }
  /* /!\ Begin End est un constructeur, ce n'est pas un motif */
  | LPAREN x=motif RPAREN                                    { x }
  | LPAREN RPAREN                                            { Unit_m }
  | x=VAR                                                    { Var_m(x) }
  | x=motif COMMA y=motif                                    { 
                                                                match y with  
                                                                |Tuple_m(a,b,c,bl) when bl = true -> Tuple_m(x,a,b::c,true)
                                                                |_ -> Tuple_m(x,y,[],true)  
                                                            }
  | LBRACKET motif_listes                                   { $2 }
  | motif CONS motif                                        { match $3 with
                                                              | List_m l -> List_m ($1::l) 
                                                              | _ -> List_m ($1::$3::[Var_m "$"])
                                                            }
  | E motif_except                                          { Unraised_Exception_m ($2) }

except:
  | E x=motif_except                                        {Unraised_Exception_m (x)}
  | x=VAR                                                   {if x = "_" then Unraised_Exception_m (Var_m (x)) else raise Not_an_exception }
  | LPAREN e=except RPAREN                                   { e }
  | BEGIN e=except END                                       { e }

motif_except:
  | LPAREN e=motif_except RPAREN                            { e }
  | VAR                                                     { Var_m $1 }
  | INT                                                     { VI_m $1 }

//Les cas de base
sexpr:
  | i=INT                                                   { VI i }
  | b=BOOL                                                  { VB b }
  | LPAREN RPAREN                                           { Unit }
  | BEGIN END                                               { Unit }
  | x=VAR                                                   { Var(x) }
  | EXCLAMATION_POINT x=VAR                                 { Expr_ref(Var x) }
  | EXCLAMATION_POINT LPAREN e=expression RPAREN            { Expr_ref(e) }
  | EXCLAMATION_POINT BEGIN e=expression END                { Expr_ref(e) }
  | LBRACKET listes                                         { $2 }
  | LPAREN e=expression RPAREN                              { match e with 
                                                              | Tuple(a,b,c,_) -> Tuple(a,b,c,false)
                                                              | _ -> e }                                                
  | BEGIN e=expression END                                  { match e with 
                                                              | Tuple(a,b,c,_) -> Tuple(a,b,c,false)
                                                              | _ -> e }                                                

//gere les applications et les variables
applic:
  | f=applic e=sexpr                                        { App(f, e) }
  | e=sexpr                                                 { e } 

//Pour les fonctions de plusieurs variables definies avec un egal
var_list_equal:
  | h=motif t=var_list_equal                                  { Fun(h, t) }
  | x=motif EQUAL e1=expression                               { Fun(x, e1) }// x->(y->(z-> x+y+z))

//Pour les fonctions de plusieurs motifs definies avec une fleche
var_list_arrow:
  | h=motif t=var_list_arrow                                 { Fun(h, t) }
  | x=motif RARROW e1=expression                              { Fun(x, e1) }
