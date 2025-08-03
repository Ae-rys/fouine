open Expr
open Unification
open Affichage

exception WrongType
let gensym_v2 =
  (*Crée les variables Xi à la volée*)
  let counter = ref 0 in
  fun () ->
    incr counter;
    "X" ^ string_of_int !counter

let specialize (v_list : var list) (t1 : t) : t =
  (*spécialise une variable polymorphe lorsqu'on l'évalue. Toutes les variables sont considérées polymorphes, certaines avec "forall (ensemble vide), type" *)

  let dict2 = Hashtbl.create 100 in

  List.iter (fun x -> let c = gensym_v2() in Hashtbl.add dict2 x ([], Var_t c)) v_list;

  let rec specialize_aux (t' : t) : t =
    match t' with
      | VI_t | VB_t | Unit_t -> t'
      | Unraised_Exception_t t -> (Unraised_Exception_t (specialize_aux t))
      | Fun_t (t1, t2) -> (Fun_t (specialize_aux t1, specialize_aux t2))
      | Ref_t t1 -> Ref_t (specialize_aux t1)
      | Tuple_t (t1, t2, t_list) -> Tuple_t (specialize_aux t1, specialize_aux t2, List.map specialize_aux t_list)
      | List_t t1 -> List_t (specialize_aux t1)
      | Exception_t t1 -> Exception_t (specialize_aux t1)

      (*Il n'y a qu'ici qu'il se passe quelque chose*)
      | Var_t v1 -> (try let (_, x) = (Hashtbl.find dict2 v1) in x with Not_found -> Var_t v1)

    in

    specialize_aux t1

let rec get_unconstrained_variable (tsols : t) : var list =
  (* On récupère les variables non-contraintes dans le type tsols. C'est à dire les variables que l'on peut alpha renommer. 
  Cela marche car tsols est "snd (unify ...)" , et donc tous les Xi qui restent dans tsols sont ceux dont le type n'est pas contraint *)
  match tsols with 
    | VI_t | VB_t | Unit_t -> []
    | Unraised_Exception_t t -> get_unconstrained_variable t
    | Fun_t (t1, t2) -> List.sort_uniq (fun a b -> if a<b then -1 else if a>b then 1 else 0) ((get_unconstrained_variable t1) @ (get_unconstrained_variable t2))
    | Ref_t t1 -> get_unconstrained_variable t1
    | Tuple_t (t1, t2, t_list) -> List.sort_uniq (fun a b -> if a<b then -1 else if a>b then 1 else 0) (get_unconstrained_variable t1 @ get_unconstrained_variable t2 @ (List.fold_left (fun acc x -> (get_unconstrained_variable x) @ acc) [] t_list))
    | List_t t1 -> get_unconstrained_variable t1
    | Exception_t t1 -> get_unconstrained_variable t1
    | Var_t v1 -> [v1]

let rec is_inside (c : var) (t1 : t) : bool =
  (*teste si c apparaît dans t1*)
  match t1 with
  | VI_t | VB_t | Unit_t -> false
  | Unraised_Exception_t t -> is_inside c t
  | Fun_t (t, t') -> is_inside c t' && not (is_inside c t)
  | Var_t v1 -> v1 = c
  | Ref_t t -> is_inside c t
  | Tuple_t (t, t', t_list) -> is_inside c t || is_inside c t' || List.exists (is_inside c) t_list
  | List_t t -> is_inside c t
  | Exception_t t -> is_inside c t

let expr_to_problem_poly (expression : expr) : problem_extended * ((var, t_schema) Hashtbl.t) =
  (*prend une expression, renvoie un problem_extended (c'est à dire une liste de contraintes et un type global), ainsi que le dictionnaire des types à afficher*)

  let dict0 = Hashtbl.create 100 in

  let rec expr_to_problem_aux dict (is_motif : bool) (e : expr) : problem_extended * bool =

    let new_dict dict = 
      if is_motif then dict else Hashtbl.copy dict
    in

  let rec generalize (dict : (var, t_schema) Hashtbl.t) (m : motif) (tsols : t) (to_generalize : bool) : problem =
  (*ajoute les forall (sous la forme d'une liste) à un type. to_generalize nous dit s'il faut généraliser ou non. Met tout ça dans le dictionnaire dict*)
    match m, tsols with

    (*Si on a une variable à droite, on apppelle expr_to_problem_aux pour créer les variables qui apparaissent dans le motif m dans dict, puis on ajoute des contraintes. Cela peut arriver dans les fonctions (il faut que x soit une variables liée)*)
    |_ , Var_t x -> let pb_m = fst(expr_to_problem_aux dict true (motif_into_expr m)) in (fst pb_m @ [Var_t x, snd pb_m])

    (*Sinon, on ajoute les variables du motif au dictionnaire, sous le bon type*)

    | VI_m _, VI_t | VB_m _, VB_t | Unit_m, Unit_t  -> []

    | Tuple_m (m1, m2, m_list, _), Tuple_t (t1, t2, t_list) -> let l3 = ref [] in let l1 = generalize dict m1 t1 to_generalize in let l2 = generalize dict m2 t2 to_generalize in List.iter2 (fun x t -> l3 := !l3 @ generalize dict x t to_generalize) m_list t_list ; l1 @ l2 @ !l3

    | List_m [q_list; b], List_t t1 when b= Var_m "$" -> generalize dict q_list (List_t (t1)) to_generalize
    | List_m [], List_t _ -> []
    | List_m (a::q), List_t t1 -> (generalize dict a t1 to_generalize) @ (generalize dict (List_m q) (List_t t1) to_generalize)

    | Unraised_Exception_m m, Unraised_Exception_t t -> let l = generalize dict m t to_generalize in l

    (*C'est ici qu'il se passe quelque chose*)
    | Var_m s1, _ -> (if s1 <> "_" then Hashtbl.replace dict s1 ((if to_generalize then get_unconstrained_variable tsols else []), tsols)) ; []

    |_ -> print_newline(); print_newline(); Printf.printf "motif :\n" ; affiche_motif_expr m; Printf.printf "type :\n"; print_type tsols; print_newline(); print_newline(); raise WrongType
    in

    (*On crée des nouveaux dictionnaires pour bien partitionner les calculs*)
    let dict2 = new_dict dict in
    let dict3 = new_dict dict in
    let dict4 = new_dict dict in

    match e with
    | VI _ -> ([], VI_t), true
    | VB _ -> ([] , VB_t), true
    | Unit -> ([], Unit_t), true

    (*on fait toujours attention au booléen "to_generalize" pour savoir si on a le droit de généraliser*)
    | Unraised_Exception e -> let pb, to_generalize = expr_to_problem_aux dict2 is_motif e in
                                ([(VI_t, snd pb)] @ fst pb, Unraised_Exception_t VI_t), to_generalize   

    (*Si jamais on était en train de traiter un motif, on l'ajoute dans dict sous le nom "c". Sinon, on va chercher sa valeur dans dict*)
    | Var x -> (match x with
                |"_" -> let c = gensym_v2() in ([], Var_t c), false
                | _ -> if is_motif then (let c = gensym_v2() in 
                        Hashtbl.replace dict x ([], (Var_t c)); ([], Var_t c), true
                        ) else
                          (try (
                            let var_l, t1 = Hashtbl.find dict x in ([], specialize var_l t1), true
                          ) with e -> Printf.printf "%s not defined yet (contraintes) \n" x; raise e)
    )

    (*Simple*)
    | Binary_op (binop, e1, e2) -> (match binop with
                                    | Add | Min | Mul | Div -> let pb1, to_generalize1 = expr_to_problem_aux dict2 is_motif e1 in
                                                                let pb2, to_generalize2 = expr_to_problem_aux dict3 is_motif e2 in
                                                                  ([(snd pb1, VI_t); (snd pb2, VI_t)] @ fst pb1 @ fst pb2, VI_t), to_generalize1 && to_generalize2

                                    | Inf | Inf_strict | Sup | Sup_strict -> let pb1, to_generalize1 = expr_to_problem_aux dict2 is_motif e1 in
                                                                                let pb2, to_generalize2 = expr_to_problem_aux dict3 is_motif e2 in
                                                                                ([(snd pb1, snd pb2)] @ fst pb1 @ fst pb2, VB_t), to_generalize1 && to_generalize2

                                    | Or | And -> let pb1, to_generalize1 = expr_to_problem_aux dict2 is_motif e1 in
                                                  let pb2, to_generalize2 = expr_to_problem_aux dict3 is_motif e2 in
                                                      ([(snd pb1, VB_t); (snd pb2, VB_t)] @ fst pb1 @ fst pb2, VB_t), to_generalize1 && to_generalize2
                                      
                                    | Diff | Equal -> let pb1, to_generalize1 = expr_to_problem_aux dict2 is_motif e1 in
                                                      let pb2, to_generalize2 = expr_to_problem_aux dict3 is_motif e2 in
                                                          ([(snd pb1, snd pb2)] @ fst pb1 @ fst pb2, VB_t), to_generalize1 && to_generalize2
                                  )

    | Neg e -> let pb, to_generalize = expr_to_problem_aux dict2 is_motif e in
                  ([(snd pb, VB_t)] @ fst pb, VB_t), to_generalize

    | If_then_else (e1, e2, e3) -> let pb1, to_generalize1 = expr_to_problem_aux dict2 is_motif e1 in
                                   let pb2, to_generalize2 = expr_to_problem_aux dict3 is_motif e2 in
                                   let pb3, to_generalize3 = expr_to_problem_aux dict4 is_motif e3 in

                                   ([(snd pb2, snd pb3); (snd pb1, VB_t)] @ fst pb1 @ fst pb2 @ fst pb3, snd pb2), to_generalize1 && to_generalize2 && to_generalize3

    | Expr_ref e -> let pb, to_generalize = expr_to_problem_aux dict2 is_motif e in
                    let c = gensym_v2() in
                    ([(snd pb, Ref_t (Var_t c))] @ fst pb, Var_t c), to_generalize

    (*On ne veut pas généraliser*)
    | Ref e -> let pb, _ = expr_to_problem_aux dict2 is_motif e in  
                    (fst pb, Ref_t (snd pb)), false

    | Ref_alloc (e1, e2) -> let pb1, to_generalize1 = expr_to_problem_aux dict2 is_motif e1 in
                            let pb2, to_generalize2 = expr_to_problem_aux dict3 is_motif e2 in
                              let c = gensym_v2() in 
                                ([(snd pb1, Ref_t (Var_t c)); (snd pb2, Var_t c)] @ fst pb1 @ fst pb2, Unit_t), to_generalize1 && to_generalize2

    | Tuple (e1, e2, l_expr, _) -> let pb1, to_generalize1 = expr_to_problem_aux dict2 is_motif e1 in
                                        let pb2, to_generalize2 = expr_to_problem_aux dict3 is_motif e2 in
                                        let list_aux = List.map (let dict4 = new_dict dict in expr_to_problem_aux dict4 is_motif) l_expr in
                                        let pb_list = List.map fst (list_aux) in
                                        let to_generalize3 = List.fold_left (fun acc x -> acc && snd x) true list_aux in
                                          let pb_list_fst = List.fold_left (fun acc x -> (fst x) @ acc) [] pb_list in
                                          let c1 = gensym_v2() in
                                          let c2 = gensym_v2() in
                                          let pb_list_snd = List.map (fun x -> let c3 = gensym_v2() in (x , Var_t c3)) (List.fold_left (fun acc x -> (snd x)::acc) [] pb_list) in
                                          let c_list = List.map snd pb_list_snd in
                                            ([(snd pb1, Var_t c1); (snd pb2, Var_t c2)] @ pb_list_snd @ fst pb1 @ fst pb2 @ pb_list_fst, Tuple_t (Var_t c1, Var_t c2, c_list)), to_generalize1 && to_generalize2 && to_generalize3

    (*On fait attention au moment où il faut généraliser. On unifie directement sur e1*)
    | Let_in (m, e1, e2, _) -> let pb1, to_generalize = expr_to_problem_aux dict2 is_motif e1 in
                                  let sols = unify2 pb1 in 

                                    let l_g = generalize dict m (snd sols) to_generalize in

                                    let pb2, to_generalize2 = expr_to_problem_aux dict is_motif e2 in
                                    (l_g @ fst sols @ fst pb2, snd pb2), to_generalize2 && to_generalize (*on retire (snd pb_m, snd pb1) par rapport à "contraintes.ml" pour pouvoir être polymorphe*)

    (*Semblable à Let_in. On traite à part le cas "_", car sinon on aura "_" qui va apparaître dans le dictionnaire, ce qui serait malheureux*)
    | Let_in_rec (x, e1, e2, _) ->  (if x = "_" then expr_to_problem_aux dict is_motif (Let_in (Var_m "_", e1, e2, true))
                                    else(
                                    let c = gensym_v2() in 
                                    Hashtbl.replace dict x ([], (Var_t c));

                                    let dict2 = new_dict dict in

                                    let pb1, to_generalize = expr_to_problem_aux dict2 is_motif e1 in
                                    let sols = unify2 pb1 in 

                                    (*Etant donné qu'on unifie directement sur e1, on doit traiter à la main le TypeRecursion (on détecte si le type de f apparait dans le type de e1)*)
                                    if is_inside c (snd sols) then raise TypeRecursion;

                                    let l_g = generalize dict (Var_m x) (snd sols) to_generalize in

                                    let pb2, to_generalize2 = expr_to_problem_aux dict is_motif e2 in
                                    (l_g @ fst sols @ fst pb2, snd pb2), to_generalize && to_generalize2
    )
    )

    (*on apppelle expr_to_problem_aux sur m pour créer les variables qui apparaissent dans le motif m dans dict2, pour le deuxième appel*)
    | Fun (m, e) -> let pb_m, to_generalize1 = expr_to_problem_aux dict2 true (motif_into_expr m) in
                      let pb, to_generalize2 = expr_to_problem_aux dict2 false e in
                      (fst pb @ fst pb_m, Fun_t (snd pb_m , snd pb)), to_generalize1 && to_generalize2

    (*On ne veut pas généraliser*)
    | App (e1, e2) -> let pb2, _ = expr_to_problem_aux dict2 is_motif e2 in 
                        let pb1, _ = expr_to_problem_aux dict3 is_motif e1 in
                          let c =  gensym_v2() in
                            ([(snd pb1, Fun_t (snd pb2, Var_t c))] @ fst pb1 @ fst pb2, Var_t c), false

    | PrInt e -> let pb, to_generalize = expr_to_problem_aux dict2 is_motif e in
                            ([(snd pb, VI_t)] @ fst pb, VI_t), to_generalize

    | Try_with (e1, x, e2) -> let pb1, to_generalize1 = expr_to_problem_aux dict2 is_motif e1 in
                              let pb_x, _ = expr_to_problem_aux dict3 true (motif_into_expr x) in
                              let pb2, to_generalize2 = expr_to_problem_aux dict3 is_motif e2 in
                              ([(snd pb1, snd pb2); (snd pb_x, VI_t)] @ fst pb1 @ fst pb2 @ fst pb_x, snd pb2), to_generalize1 && to_generalize2

    | Match_with (e1, m_e_list) ->  let to_generalize0 = ref true in
                                    let pb1, to_generalize = expr_to_problem_aux dict2 is_motif e1 in
                                    let c = gensym_v2() in
                                    
                                    (*on traite tous les cas du match*)
                                    let pb_list = List.map (fun (x,y) -> let dict3 = new_dict dict2 in 
                                                              (*on apppelle expr_to_problem_aux sur m pour créer les variables qui apparaissent dans le motif m dans dict3*)
                                                              let pb_m, _ = expr_to_problem_aux dict3 true (motif_into_expr x) in
                                                              let pb_e, to_generalize_e = expr_to_problem_aux dict3 is_motif y in
                                                              if not to_generalize_e then to_generalize0 := false;
                                                              ((snd pb_e, Var_t c), (snd pb_m, snd pb1), fst pb_e, fst pb_m)
                                    ) m_e_list in
                                    let pb_list_res = List.fold_left (fun acc (a,b,l1,l2) -> let l1_res = List.fold_left (fun acc x -> x::acc) [] l1 in
                                                                                             let l2_res = List.fold_left (fun acc x -> x::acc) [] l2 in
                                      a::b::(l1_res @ l2_res) @ acc) [] pb_list in

                                    (pb_list_res, Var_t c), to_generalize && !to_generalize0

    | Fun_match e1 -> let c = gensym() in expr_to_problem_aux dict2 is_motif (Fun(Var_m(c), Match_with(Var(c), e1)))

    | List e_list ->  let to_generalize0 = ref true in
                      let c3 = gensym_v2() in
                      let rec aux l = match l with 
                          | [] -> [] 
                          | [a;b] when b = Var "$" -> let pb, to_generalize = expr_to_problem_aux dict2 is_motif a in (if not to_generalize then to_generalize0 := false); (snd pb, List_t (Var_t c3))::(fst pb)
                          | a::q -> let pb, to_generalize = expr_to_problem_aux dict2 is_motif a in (if not to_generalize then to_generalize0 := false); (snd pb, Var_t c3)::(fst pb)@(aux q)
                        in 
                      (aux e_list, List_t (Var_t c3)), !to_generalize0

    | Raise e ->  let pb, to_generalize = expr_to_problem_aux dict2 is_motif e in
                  ( [(snd pb, Unraised_Exception_t VI_t)] @ fst pb, Exception_t VI_t), to_generalize

  in

  let res = fst (expr_to_problem_aux dict0 false expression) in

  ( res, dict0)