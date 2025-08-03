open Expr

let gensym_v2 =
  let counter = ref 0 in
  fun () ->
    incr counter;
    "X" ^ string_of_int !counter

let expr_to_problem (expression : expr) : problem_extended * ((var , var) Hashtbl.t) =

  (* dict0 fait la correspondance entre les variables de l'expression et les variables de type. *)
  let (dict0 : (var,var) Hashtbl.t) = Hashtbl.create 100 in

  (* problem_extended : (problem, t) est un couple représentant les conditions d'une expression e et son type de sortie. *)
  let rec expr_to_problem_aux dict (is_motif : bool) (e : expr) : problem_extended =

    (* Lorsque l'on étudie un motif, nous voulons enregistrer les nouvelles variables rencontrées*)
    (* Autrement, on sectionne les problèmes, en recréant un nouveau dictionnaire. *)
    let new_dict dict = 
      if is_motif then dict else Hashtbl.copy dict
    in

    let dict2 = new_dict dict in
    let dict3 = new_dict dict in
    let dict4 = new_dict dict in


    match e with
    | VI _ -> ([], VI_t)
    | VB _ -> ([] , VB_t)
    | Unit -> ([], Unit_t)

    (* C'est une expression de la forme E k, avec k un entier *)
    | Unraised_Exception e -> let dict2 = new_dict dict in
                                let pb = expr_to_problem_aux dict2 is_motif e in
                                ([(VI_t, snd pb)] @ fst pb, Unraised_Exception_t VI_t)   

    
    | Var x -> (match x with
                |"_" -> let c = gensym_v2() in ([], Var_t c)
                | _ -> if is_motif then (let c = gensym_v2() in 
                        Hashtbl.replace dict x c; ([], Var_t c)
                        ) else
                          (try ([], Var_t( Hashtbl.find dict x )) with e -> Printf.printf "%s not defined yet (contraintes) \n" x; raise e)
    )

    (* Il suffit d'ajouter la condition de l'opération binaire *)
    | Binary_op (binop, e1, e2) -> (match binop with
                                    | Add | Min | Mul | Div -> let pb1 = expr_to_problem_aux dict2 is_motif e1 in
                                                                let pb2 = expr_to_problem_aux dict3 is_motif e2 in
                                                                  ([(snd pb1, VI_t); (snd pb2, VI_t)] @ fst pb1 @ fst pb2, VI_t)

                                    | Inf | Inf_strict | Sup | Sup_strict -> let pb1 = expr_to_problem_aux dict2 is_motif e1 in
                                                                              let pb2 = expr_to_problem_aux dict3 is_motif e2 in
                                                                                ([(snd pb1, snd pb2)] @ fst pb1 @ fst pb2, VB_t)

                                    | Or | And -> let pb1 = expr_to_problem_aux dict2 is_motif e1 in
                                                  let pb2 = expr_to_problem_aux dict3 is_motif e2 in
                                                      ([(snd pb1, VB_t); (snd pb2, VB_t)] @ fst pb1 @ fst pb2, VB_t)
                                      
                                    | Diff | Equal -> let pb1 = expr_to_problem_aux dict2 is_motif e1 in
                                                      let pb2 = expr_to_problem_aux dict3 is_motif e2 in
                                                          ([(snd pb1, snd pb2)] @ fst pb1 @ fst pb2, VB_t)
                                  )

    | Neg e -> let pb = expr_to_problem_aux dict2 is_motif e in
                  ([(snd pb, VB_t)] @ fst pb, VB_t)
    
    | If_then_else (e1, e2, e3) -> let pb1 = expr_to_problem_aux dict2 is_motif e1 in
                                   let pb2 = expr_to_problem_aux dict3 is_motif e2 in
                                   let pb3 = expr_to_problem_aux dict4 is_motif e3 in

                                   ([(snd pb2, snd pb3); (snd pb1, VB_t)] @ fst pb1 @ fst pb2 @ fst pb3, snd pb2)


    | Expr_ref e -> let pb = expr_to_problem_aux dict2 is_motif e in
                    let c = gensym_v2() in
                    ([(snd pb, Ref_t (Var_t c))] @ fst pb, Var_t c)

    | Ref e -> let pb = expr_to_problem_aux dict2 is_motif e in
                    (fst pb, Ref_t (snd pb))

    | Ref_alloc (e1, e2) -> let pb1 = expr_to_problem_aux dict2 is_motif e1 in
                            let pb2 = expr_to_problem_aux dict3 is_motif e2 in
                              let c = gensym_v2() in 
                                ([(snd pb1, Ref_t (Var_t c)); (snd pb2, Var_t c)] @ fst pb1 @ fst pb2, Unit_t)

    | Tuple (e1, e2, l_expr, _) -> let pb1 = expr_to_problem_aux dict2 is_motif e1 in
                                        let pb2 = expr_to_problem_aux dict3 is_motif e2 in
                                        let pb_list = List.map (let dict4 = new_dict dict in expr_to_problem_aux dict4 is_motif) l_expr in
                                          let pb_list_fst = List.fold_left (fun acc x -> (fst x) @ acc) [] pb_list in
                                          let c1 = gensym_v2() in
                                          let c2 = gensym_v2() in
                                          let pb_list_snd = List.map (fun x -> let c3 = gensym_v2() in (x , Var_t c3)) (List.fold_left (fun acc x -> (snd x)::acc) [] pb_list) in
                                          let c_list = List.map snd pb_list_snd in
                                            ([(snd pb1, Var_t c1); (snd pb2, Var_t c2)] @ pb_list_snd @ fst pb1 @ fst pb2 @ pb_list_fst, Tuple_t (Var_t c1, Var_t c2, c_list))

    | Let_in (m, e1, e2, _) -> let pb_m = expr_to_problem_aux dict true (motif_into_expr m) in
                                  let pb1 = expr_to_problem_aux dict2 is_motif e1 in
                                  let pb2 = expr_to_problem_aux dict is_motif e2 in
                                  ([(snd pb_m, snd pb1)] @ fst pb1 @ fst pb2 @ fst pb_m , snd pb2)

    | Let_in_rec (x, e1, e2, _) ->  (if x = "_" then expr_to_problem_aux dict is_motif (Let_in (Var_m "_", e1, e2, true))

                                    else(
                                    let c = gensym_v2() in 
                                    Hashtbl.replace dict x c;

                                    let dict2 = new_dict dict in


                                    let pb1 = expr_to_problem_aux dict2 is_motif e1 in
                                    let pb2 = expr_to_problem_aux dict is_motif e2 in

                                    ([(Var_t c, snd pb1)] @ fst pb1 @ fst pb2 , snd pb2)
                                    )
    )

    | Fun (m, e) -> let pb_m = expr_to_problem_aux dict2 true (motif_into_expr m) in
                      let pb = expr_to_problem_aux dict2 is_motif e in
                      (fst pb @ fst pb_m, Fun_t (snd pb_m , snd pb))

    | App (e1, e2) -> let pb2 = expr_to_problem_aux dict2 is_motif e2 in 
                        let pb1 = expr_to_problem_aux dict3 is_motif e1 in
                          let c =  gensym_v2() in
                            ([(snd pb1, Fun_t (snd pb2, Var_t c))] @ fst pb1 @ fst pb2, Var_t c)

    | PrInt e -> let pb = expr_to_problem_aux dict2 is_motif e in
                            ([(snd pb, VI_t)] @ fst pb, VI_t)

    | Try_with (e1, x, e2) -> let pb1 = expr_to_problem_aux dict2 is_motif e1 in
                              let pb_x = expr_to_problem_aux dict3 true (motif_into_expr x) in
                              let pb2 = expr_to_problem_aux dict3 is_motif e2 in
                              ([(snd pb1, snd pb2); (snd pb_x, VI_t)] @ fst pb1 @ fst pb2 @ fst pb_x, snd pb2)

    | Match_with (e1, m_e_list) -> let pb1 = expr_to_problem_aux dict2 is_motif e1 in
                                    let c = gensym_v2() in
                                    let pb_list = List.map (fun (x,y) -> let dict3 = new_dict dict2 in 
                                                              let pb_m = expr_to_problem_aux dict3 true (motif_into_expr x) in
                                                              let pb_e = expr_to_problem_aux dict3 is_motif y in
                                                              ((snd pb_e, Var_t c), (snd pb_m, snd pb1), fst pb_e, fst pb_m)
                                    ) m_e_list in
                                    let pb_list_res = List.fold_left (fun acc (a,b,l1,l2) -> let l1_res = List.fold_left (fun acc x -> x::acc) [] l1 in
                                                                                             let l2_res = List.fold_left (fun acc x -> x::acc) [] l2 in
                                      a::b::(l1_res @ l2_res) @ acc) [] pb_list in
                        
                                    (pb_list_res, Var_t c)

    | Fun_match e1 -> let c = gensym() in expr_to_problem_aux dict2 is_motif (Fun(Var_m(c), Match_with(Var(c), e1)))

    | List e_list ->  let c3 = gensym_v2() in
                      let rec aux l = match l with 
                          | [] -> [] 
                          | [a;b] when b = Var "$" -> let dict2 = new_dict dict in let pb = expr_to_problem_aux dict2 is_motif a  in (snd pb, List_t (Var_t c3))::(fst pb)
                          | a::q -> let dict2 = new_dict dict in let pb = expr_to_problem_aux dict2 is_motif a in (snd pb, Var_t c3)::(fst pb)@(aux q)
                        in 
                      (aux e_list, List_t (Var_t c3))

    | Raise e ->  let pb = expr_to_problem_aux dict2 is_motif e in
                  ( [(snd pb, Unraised_Exception_t VI_t)] @ fst pb, Exception_t VI_t)

  in

  (expr_to_problem_aux dict0 false expression, dict0)