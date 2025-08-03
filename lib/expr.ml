(*Sert à créer des variables libres à la volée, pour le mot-clé "function" et les fonctions qui utilisent des tuples*)
let gensym =
  let counter = ref 0 in
  fun () ->
    incr counter;
    "$" ^ string_of_int !counter

type binop =
  | Add
  | Min
  | Mul
  | Div
  | Or
  | And 
  | Inf
  | Inf_strict
  | Sup
  | Sup_strict
  | Diff
  | Equal

(*On n'a pas de type motif, le type motif est inclus dans expr. C'est eval qui fait la différence entre un motif et un expr*)

type valeur = VI_v of int | VB_v of bool | Unit_v | VR_v of int  | Tuple_v of valeur*valeur*valeur list | Exception_v of int | Unraised_Exception_v of expr
    (* pour les fonctions incomplètes, on garde simplement l'environnement et l'expression. *)
    | F_v of string*expr*((string,valeur) Hashtbl.t)*(string*valeur) option 
    | VL_v of valeur list 

and expr =
  | VI of int
  | VB of bool
  | Unit
  | Unraised_Exception of expr

  | Var of string 
  | Binary_op of binop*expr*expr
  | Neg of expr
  | If_then_else of expr*expr*expr

  | Expr_ref of expr 
  | Ref of expr 
  | Ref_alloc of expr*expr

  | Tuple of expr*expr*expr list * bool

  (*Le booléen nous donne si c'est un let ... in ou un let ... ;;*)
  | Let_in of motif*expr*expr*bool
  | Let_in_rec of string*expr*expr*bool

  | Fun of motif*expr
  | App of expr*expr

  | PrInt of expr

  | Try_with of expr*motif*expr
  | Match_with of expr*(motif*expr) list
  | Fun_match of (motif*expr) list 

  | List of expr list

  | Raise of expr

and motif =
  | VI_m of int
  | VB_m of bool
  | Var_m of string
  | Unit_m

  | Tuple_m of motif*motif*motif list * bool

  | List_m of motif list

  | Unraised_Exception_m of motif

(* Pour simplifier le traitement des motifs *)  
let rec motif_into_expr (m : motif) : expr =
  match m with
  | VI_m k -> VI k
  | VB_m b -> VB b
  | Var_m s -> Var s
  | Unit_m -> Unit
  | Tuple_m (m1,m2,m3,_) -> Tuple (motif_into_expr m1,motif_into_expr m2,List.map motif_into_expr m3,true)
  | List_m m_list -> List (List.map motif_into_expr m_list)
  | Unraised_Exception_m m -> Unraised_Exception (motif_into_expr m)


(* Types nécessaires pour définir les termes *)

(* Types des variables *)
type var = string

(* Types des opérateurs/fonctions dans la signature des termes *)
type symbol = string

(* Type des termes : Un terme est soit une variables, soit une fonction (opérateur) appliqué à une liste d'arguments *)
type t = 
  | VI_t
  | VB_t
  | Unit_t
  | Unraised_Exception_t of t (*forcément E of int*)
  | Fun_t of t*t
  | Var_t of var
  | Ref_t of t
  | Tuple_t of t*t*t list
  | List_t of t
  | Exception_t of t (*forcément E of int*)

type problem = (t * t) list (* intuitivement, (t1,t2) signifie que t1 être du même type *)

type problem_extended = problem * t (* de la forme (contraintes, type de la formule totale) *)

type t_schema = var list * t (*pour le polymorphisme*)