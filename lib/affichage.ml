open Expr
open Format

exception VariableDoesNotExist

let showsrc = ref false

let debug = ref false

let showtypes = ref false

let notypes = ref false

let monotype = ref false

(*sert pour affiche_expr*)
let binop_to_string_expr = function
  | Add -> "Add("
  | Min -> "Min("
  | Mul -> "Mul("
  | Div -> "Div("
  | Or -> "Or("
  | And -> "And("
  | Inf -> "Inf("
  | Inf_strict -> "Inf_strict("
  | Sup -> "Sup("
  | Sup_strict -> "Sup_strict("
  | Diff -> "Diff("
  | Equal -> "Equal("

(*sert pour affiche_source*)
let binop_to_string_source = function
| Add -> " + "
| Min -> " - "
| Mul -> " * "
| Div -> " / "
| Or -> " || "
| And -> " && "
| Inf -> " <= "
| Inf_strict -> " < "
| Sup -> " >= "
| Sup_strict -> " > "
| Diff -> " <> "
| Equal -> " = "

let rec affiche_motif_expr_aux fmt (m : motif) : unit =
  let aff_aux1 s1 a s2 = 
    fprintf fmt "%s%a%s" s1 affiche_motif_expr_aux a s2
  in

  match m with
  | VI_m(k) -> (fprintf fmt "%d" k)
  | VB_m (true) -> (fprintf fmt "true")
  | VB_m (false) ->(fprintf fmt "false")
  | Var_m (s) -> fprintf fmt "Var(%s)" s
  | Unit_m -> (fprintf fmt "()")

  | Tuple_m (m1,m2,m3,_) -> 
    fprintf fmt "Tuple(";
      open_box 2;  
      let n = List.length (m1::m2::m3) in
      List.iteri (fun k x -> if k = n-1 then fprintf fmt "%a" affiche_motif_expr_aux x else fprintf fmt "%a%s" affiche_motif_expr_aux x ", ") (m1::m2::m3);
      close_box ();  
      fprintf fmt ")"

  | List_m (l) ->
    open_box 2;  
      let n = List.length l in
      if n > 0 && List.nth l (n-1) = Var_m("$") then (
          fprintf fmt "List_cons(";
          List.iteri (fun k x -> if k != n-1 then (
            if List.nth l (k+1) = Var_m("$") then fprintf fmt "%a" affiche_motif_expr_aux x else fprintf fmt "%a%s" affiche_motif_expr_aux x ", "
            )
            ) l;
            fprintf fmt ")"

      )else(
          fprintf fmt "List(";
          List.iteri (fun k x -> if k = n-1 then fprintf fmt "%a" affiche_motif_expr_aux x else fprintf fmt "%a%s" affiche_motif_expr_aux x ", ") l;
          fprintf fmt ")"
        );

  | Unraised_Exception_m m1 -> aff_aux1 "E(" m1 ")"


and affiche_motif_expr v = affiche_motif_expr_aux std_formatter v; print_newline ()


let rec affiche_motif_source_aux fmt (m : motif) : unit =
  let aff_aux1 s1 a s2 = 
    fprintf fmt "%s%a%s" s1 affiche_motif_source_aux a s2
  in

  match m with
  | VI_m(k) -> (fprintf fmt "%d" k)
  | VB_m (true) -> (fprintf fmt "true")
  | VB_m (false) ->(fprintf fmt "false")
  | Var_m (s) -> fprintf fmt "%s" s
  | Unit_m -> (fprintf fmt "()")

  | Tuple_m (m1,m2,m3,_) -> 
    fprintf fmt "(";
    open_box 2;  
    let n = List.length (m1::m2::m3) in
    List.iteri (fun k x -> if k = n-1 then fprintf fmt "%a" affiche_motif_source_aux x else fprintf fmt "%a%s" affiche_motif_source_aux x ", ") (m1::m2::m3);
    close_box ();  
    fprintf fmt ")"

  | List_m (l) ->
    open_box 2;  
    let n = List.length l in
    if n > 0 && List.nth l (n-1) = Var_m("$") then 
        List.iteri (fun k x -> if k != n-1 then (
          if List.nth l (k+1) = Var_m("$") then fprintf fmt "%a" affiche_motif_source_aux x else fprintf fmt "%a::" affiche_motif_source_aux x
          )
          ) l 

    else(
        fprintf fmt "[";
        List.iteri (fun k x -> if k = n-1 then fprintf fmt "%a" affiche_motif_source_aux x else fprintf fmt "%a%s" affiche_motif_source_aux x "; ") l;
        fprintf fmt "]"
      );
    close_box ()

  | Unraised_Exception_m m1 -> aff_aux1 "E (" m1 ")"

and affiche_motif_source v = affiche_motif_source_aux std_formatter v; print_newline ()

(*Affiche une expression de manière parenthésée*)
and affiche_expr e = 
  let rec affiche_expr_aux fmt (e : expr) =
    let aff_aux1 s1 a s2 = 
      fprintf fmt "%s%a%s" s1 affiche_expr_aux a s2
    in
    let aff_aux2 s1 a s2 b s3 = 
      fprintf fmt "%s%a%s%a%s" s1 affiche_expr_aux a s2 affiche_expr_aux b s3
    in
    let aff_aux3 s1 a s2 b s3 c s4 = 
      fprintf fmt "%s%a%s%a%s%a%s" s1 affiche_expr_aux a s2 affiche_expr_aux b s3 affiche_expr_aux c s4
    in

    let aff_aux2_motif s1 a s2 b s3 = 
      fprintf fmt "%s%a%s%a%s" s1 affiche_motif_expr_aux a s2 affiche_expr_aux b s3
    in
    let aff_aux3_motif_1 s1 a s2 b s3 c s4 = 
      fprintf fmt "%s%a%s%a%s%a%s" s1 affiche_motif_expr_aux a s2 affiche_expr_aux b s3 affiche_expr_aux c s4
    in

    let aff_aux3_motif_2 s1 a s2 b s3 c s4 = 
      fprintf fmt "%s%a%s%a%s%a%s" s1 affiche_expr_aux a s2 affiche_motif_expr_aux b s3 affiche_expr_aux c s4
    in

    match e with
    | VI k -> (fprintf fmt "%d" k)
    | VB (true) -> (fprintf fmt "true")
    | VB (false) -> (fprintf fmt "false")
    | Unit -> (fprintf fmt "()")
    | Var x -> fprintf fmt "Var(%s)" x
    | Unraised_Exception(e) -> fprintf fmt "E("; affiche_expr e; fprintf fmt ")"
    | Expr_ref e1 -> aff_aux1 "Expr_ref(" e1 ")"
    | Binary_op(b, e1, e2) -> aff_aux2 (binop_to_string_expr b) e1 ", " e2 ")"
    | Neg(e) -> aff_aux1 "Neg(" e ")"
    | If_then_else(e1, e2, e3) -> 
        open_box 2; 
        aff_aux3 "If_then_else(" e1 ", " e2 ", " e3 ")"; 
        close_box ()
    | Let_in(e1, e2, e3, _) -> 
        open_box 2; 
        aff_aux3_motif_1 "Let_in(" e1 ", " e2 ", " e3 ")"; 
        close_box ()
    | Let_in_rec(x, e1, e2, _) -> 
        open_box 2; 
        aff_aux3 "Let_in_rec(" (Var x) ", " e1 ", " e2 ")"; 
        close_box ()
    | Ref(e1) -> aff_aux1 "Ref(" e1 ")"
    | Tuple(e1, e2, e3,_) -> 
        fprintf fmt "Tuple(";
        open_box 2;  
        let n = List.length (e1::e2::e3) in
        List.iteri (fun k x -> if k = n-1 then fprintf fmt "%a" affiche_expr_aux x else fprintf fmt "%a%s" affiche_expr_aux x ", ") (e1::e2::e3);
        close_box ();  
        fprintf fmt ")"
    | Ref_alloc(x, e1) -> aff_aux2 "Ref_alloc(" x ", " e1 ")"
    | App(e1, e2) -> aff_aux2 "App(" e1 ", " e2 ")"
    | Fun(e1, e2) -> aff_aux2_motif "Fun(" e1 ", " e2 ")"
    | PrInt(e1) -> aff_aux1 "prInt(" e1 ")"
    | Try_with(e1, e2, e3) -> 
        open_box 2; 
        aff_aux3_motif_2 "Try_with(" e1 ", " e2 ", " e3 ")"; 
        close_box ()
    | Match_with(e1, l) -> 
        fprintf fmt "Match_with(";
        open_box 2;  
        fprintf fmt "%a%s" affiche_expr_aux e1 ", ";
        let n = List.length l in
        List.iteri (fun k (e2, e3) -> if k = n-1 then aff_aux2_motif "Case(" e2 ", " e3 ")" else aff_aux2_motif "Case(" e2 ", " e3 "), ") l;
        close_box ();
        fprintf fmt ")"
    | Fun_match l -> 
      fprintf fmt "Fun_match(";
      open_box 2;  
      let n = List.length l in
      List.iteri (fun k (e2, e3) -> if k = n-1 then aff_aux2_motif "Case(" e2 ", " e3 ")" else aff_aux2_motif "Case(" e2 ", " e3 "), ") l;
      close_box ();
      fprintf fmt ")"
    | List l -> 
      open_box 2;  
      let n = List.length l in
      if n > 0 && List.nth l (n-1) = Var("$") then (
          fprintf fmt "List_cons(";
          List.iteri (fun k x -> if k != n-1 then (
            if List.nth l (k+1) = Var("$") then fprintf fmt "%a" affiche_expr_aux x else fprintf fmt "%a%s" affiche_expr_aux x ", "
            )
            ) l;
            fprintf fmt ")"

      )else(
          fprintf fmt "List(";
          List.iteri (fun k x -> if k = n-1 then fprintf fmt "%a" affiche_expr_aux x else fprintf fmt "%a%s" affiche_expr_aux x ", ") l;
          fprintf fmt ")"
        );
    | Raise e1 -> aff_aux1 "Raise(" e1 ")"

  in
  affiche_expr_aux std_formatter e;
  pp_print_flush std_formatter ()

(*Affiche une expression de manière lisible par ocaml*)
and affiche_source e = 

let rec affiche_source_aux fmt (e : expr) =

  let aff_aux1 s1 a s2 = 
    fprintf fmt "(%s%a%s)" s1 affiche_source_aux a s2
  in
  let aff_aux2 s1 a s2 b s3 = 
    fprintf fmt "(%s%a%s%a%s)" s1 affiche_source_aux a s2 affiche_source_aux b s3
  in
  let aff_aux3 s1 a s2 b s3 c s4 = 
    fprintf fmt "(%s%a%s%a%s%a%s)" s1 affiche_source_aux a s2 affiche_source_aux b s3 affiche_source_aux c s4
  in

  let aff_aux2_motif s1 a s2 b s3 = 
    fprintf fmt "%s%a%s%a%s" s1 affiche_motif_source_aux a s2 affiche_source_aux b s3
  in
  let aff_aux3_motif_1 s1 a s2 b s3 c s4 = 
    fprintf fmt "%s%a%s%a%s%a%s" s1 affiche_motif_source_aux a s2 affiche_source_aux b s3 affiche_source_aux c s4
  in

  let aff_aux3_motif_2 s1 a s2 b s3 c s4 = 
    fprintf fmt "%s%a%s%a%s%a%s" s1 affiche_source_aux a s2 affiche_motif_source_aux b s3 affiche_source_aux c s4
  in

  match e with
  | VI k -> (fprintf fmt "%d" k)
  | VB (true) -> (fprintf fmt "true")
  | VB (false) -> (fprintf fmt "false")
  | Unit -> (fprintf fmt "()")
  | Var x -> fprintf fmt "%s" x
  | Unraised_Exception(e) -> fprintf fmt "E("; affiche_source e; fprintf fmt ")"
  | Expr_ref e1 -> aff_aux1 "!(" e1 ")"
  | Binary_op(b, e1, e2) -> aff_aux2 "(" e1 (")" ^ binop_to_string_source b ^ "(") e2 ")"

  | Neg(e) -> aff_aux1 "not " e ""
  | If_then_else(e1,e2,e3) -> 
    open_box 2; 
    aff_aux3 "if " e1 " then " e2 " else " e3 "";
    close_box ()
  | Let_in(e1, e2, e3, _) -> 
    open_box 2; 
    aff_aux3_motif_1 "let " e1 " = " e2 " in " e3 "";
    close_box ()
  | Let_in_rec(x, e1, e2, false) -> 
    open_box 2; 
    aff_aux3 "let rec " (Var(x)) " = " e1 " in " e2 "";
    close_box ()
  | Let_in_rec(x, e1, e2, true) -> 
    open_box 2; 
    aff_aux3 "let rec " (Var(x)) " = " e1 ";; " e2 "";
    close_box ()
  | Ref(e1) -> aff_aux1 "ref " e1 ""
  | Tuple(e1, e2, e3,_) -> 
    fprintf fmt "(";
    open_box 2;  
    let n = List.length (e1::e2::e3) in
    List.iteri (fun k x -> if k = n-1 then fprintf fmt "%a" affiche_source_aux x else fprintf fmt "%a%s" affiche_source_aux x ", ") (e1::e2::e3);
    close_box ();  
    fprintf fmt ")"

  | Ref_alloc(x, e1) -> aff_aux2 "" x " := " e1 ""
  | App(e1, e2) -> aff_aux2 "" e1 " " e2 ""
  | Fun(e1, e2) -> aff_aux2_motif "fun " e1 " -> " e2 ""
  | PrInt(e1) -> aff_aux1 "prInt (" e1 ")"

  | Try_with(e1, e2, e3) -> 
    open_box 2; 
    aff_aux3_motif_2 "try " e1 " with | E " e2 " -> " e3 "";
    close_box ()
  | Match_with(e1, l) -> 
    fprintf fmt "match %a with " affiche_source_aux e1;
    open_box 2;  
    List.iter (fun (e2,e3) -> aff_aux2_motif "|" e2 " -> " e3 " ") l;
    close_box ()
  | Fun_match l -> 
    fprintf fmt "function "; 
    open_box 2;  
    List.iter (fun (e2,e3) -> aff_aux2_motif "|" e2 " -> " e3 " ") l;
    close_box ()
  | List l -> 
    open_box 2;  
    let n = List.length l in
    if n > 0 && List.nth l (n-1) = Var("$") then 
        List.iteri (fun k x -> if k != n-1 then (
          if List.nth l (k+1) = Var("$") then fprintf fmt "%a" affiche_source_aux x else fprintf fmt "%a::" affiche_source_aux x
          )
          ) l 

    else(
        fprintf fmt "[";
        List.iteri (fun k x -> if k = n-1 then fprintf fmt "%a" affiche_source_aux x else fprintf fmt "%a%s" affiche_source_aux x "; ") l;
        fprintf fmt "]"
      );
    close_box ()
    | Raise e1 -> aff_aux1 "raise(" e1 ")"

    in
    affiche_source_aux std_formatter e;
    pp_print_flush std_formatter ()


(*est utilisée dans eval.ml, pour les erreurs*)
let rec affiche_valeur_expr_aux fmt (v : valeur) =
  match v with 
  | VI_v k -> (fprintf fmt "%d" k)
  | VB_v (true) -> (fprintf fmt "true")
  | VB_v (false) -> (fprintf fmt "false")
  | Unit_v -> (fprintf fmt "()")

  (*on ne tombe jamais dans le cas VR quand on appelle cette fonction depuis affiche_expr ou affiche_source*)
  | VR_v v ->(fprintf fmt "ref {content in memory case %d" v); fprintf fmt "}" 

  | F_v _ -> (fprintf fmt "function : ? -> ?")
  | Tuple_v (v1, v2, v3) -> fprintf fmt "Tuple : "; List.iter (fun x -> affiche_valeur_expr x) (v1::v2::v3)

  | Exception_v (i) -> print_string "Raise(E "; print_int i; print_string ")"
  | Unraised_Exception_v(e) -> fprintf fmt "E("; affiche_expr e; fprintf fmt ")"
  | VL_v l -> fprintf fmt "List("; List.iter (fun v1 -> affiche_valeur_expr_aux fmt v1; fprintf fmt ";") l; fprintf fmt ")"

and affiche_valeur_expr v = affiche_valeur_expr_aux std_formatter v; print_newline ()

let rec print_type (tt : t) : unit =
  (*affiche un type*)
  match tt with
  | VI_t -> Printf.printf  "int"
  | VB_t ->  Printf.printf "bool"
  | Unit_t -> Printf.printf  "unit"
  | Unraised_Exception_t _ -> Printf.printf  "Unraised exception of int"
  | Var_t x -> Printf.printf "%s" x
  | Fun_t (t1, t2) -> Printf.printf "("; print_type t1; Printf.printf " -> "; print_type t2; Printf.printf ")"
  | Ref_t t -> print_type t; Printf.printf " ref"
  | Tuple_t (t1, t2, t_list) -> Printf.printf "Tuple ("; print_type t1; Printf.printf ", "; print_type t2; List.iter (fun t -> Printf.printf ", "; print_type t) t_list; Printf.printf ")"
  | List_t t -> Printf.printf "List of "; print_type t
  | Exception_t _ -> Printf.printf "Exception of int"


let print_problem (pb : problem_extended) : unit =
  (*Utilise print_type pour afficher un problème. Sert pour le débogage*)

  List.iter (fun x -> Printf.printf "("; print_type (fst x); Printf.printf " = "; print_type (snd x); Printf.printf "); "; print_newline()) (fst pb);
  Printf.printf  "( - : "; print_type (snd pb); Printf.printf ")"; print_newline()

let affiche_types (sols : problem_extended) (types_to_show : (var, var) Hashtbl.t) : unit =
  (*une fois qu'on a tout unifié, se charge d'afficher les types nécessaires, dans le cas monotype*)
  Hashtbl.iter (fun key value -> (
                                List.iter (fun x -> let (a,b) = x in if a = Var_t value then (Printf.printf "%s : " key; print_type b; print_newline())) (fst sols))
              ) types_to_show;
  Printf.printf "- : "; print_type (snd sols); print_newline()

let specialize_affich sol_list (v_list : var list) (t1 : t) : t =
(*Unif renvoie les types de tous les Xi en présence, mais si on a une fonction de 
type X1 -> X2 par exemple (donc qui possède des variables non polymorphe), il faut 
remplacer X1 et X2 par leurs vrais types. C'est cette fonction qui s'en charge. 
On saura qu'il faut afficher telle ou telle fonction car elle sera dans types_to_show, cf. plus bas*)

let rec specialize_aux (t' : t) : t =
  match t' with
    | VI_t | VB_t | Unit_t -> t'
    | Unraised_Exception_t t -> (Unraised_Exception_t (specialize_aux t))
    | Fun_t (t1, t2) -> (Fun_t (specialize_aux t1, specialize_aux t2))
    | Var_t v1 -> (if List.exists (fun x -> v1 = x) v_list then Var_t v1 else try let _,b = List.find (fun x -> let a,_ = x in a = Var_t v1) sol_list in b with Not_found -> print_string (v1 ^ " : ") ; raise VariableDoesNotExist)
    | Ref_t t1 -> Ref_t (specialize_aux t1)
    | Tuple_t (t1, t2, t_list) -> Tuple_t (specialize_aux t1, specialize_aux t2, List.map specialize_aux t_list)
    | List_t t1 -> List_t (specialize_aux t1)
    | Exception_t t1 -> Exception_t (specialize_aux t1)
  in

  specialize_aux t1


let affiche_types_poly (sols : problem_extended) (types_to_show : (var, t_schema) Hashtbl.t) : unit =
  (*une fois qu'on a tout unifié, se charge d'afficher les types nécessaires, dans le cas monotype*)
  Hashtbl.iter (fun key value ->  (Printf.printf "%s : " key; List.iter (fun x -> Printf.printf "forall %s, " x) (fst value); print_type (specialize_affich (fst sols) (fst value) (snd value)); print_newline())) types_to_show;
  Printf.printf "- : "; print_type (snd sols); print_newline()

