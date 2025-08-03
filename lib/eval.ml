open Expr
open Affichage

exception Bad_user of string
exception Not_Matching of string
exception Conflicting_types
exception Confusion 
exception Exception_val of int 


let compare_type (v1 : valeur) (v2 : valeur)  = 
  match v1,v2 with
  | VI_v _, VI_v _ -> 1 | Unit_v, Unit_v -> 2| VB_v _, VB_v _ -> 3
  | _,_ -> 0

(* semantique operationnelle a grands pas *)
let binop_to_value_function bin (v1 : valeur) (v2 : valeur) : valeur = match bin, v1, v2 with
| Add, VI_v k1, VI_v k2 -> VI_v (k1+k2)
| Mul, VI_v k1, VI_v k2  -> VI_v (k1 * k2)
| Div, VI_v k1, VI_v k2  -> VI_v (k1 / k2)
| Min, VI_v k1, VI_v k2 -> VI_v (k1 - k2)
| Or, VB_v k1,VB_v k2 -> VB_v (k1 || k2)
| And, VB_v k1, VB_v k2 -> VB_v (k1 && k2)

| Inf, VI_v k1,VI_v k2 -> VB_v (k1 <= k2)
| Inf, VL_v k1, VL_v k2 -> VB_v (k1 <= k2)
| Inf, Tuple_v (a1,b1,c1),Tuple_v (a2,b2,c2) 
  ->let k1 = (a1,b1,c1) in let k2 = (a2,b2,c2) in  VB_v (k1 <= k2)
| Inf_strict, VI_v k1,VI_v k2 -> VB_v (k1 < k2)
| Inf_strict, VL_v k1, VL_v k2 -> VB_v (k1 < k2)
| Inf_strict, Tuple_v (a1,b1,c1),Tuple_v (a2,b2,c2)
  -> let k1 = (a1,b1,c1) in let k2 = (a2,b2,c2) in VB_v (k1 < k2)
| Sup, VI_v k1,VI_v k2 -> VB_v (k1 >= k2)
| Sup, VL_v k1, VL_v k2 ->  VB_v (k1 >= k2)
| Sup, Tuple_v (a1,b1,c1),Tuple_v (a2,b2,c2)  
  ->let k1 = (a1,b1,c1) in let k2 = (a2,b2,c2) in VB_v (k1 >= k2)
| Sup_strict, VI_v k1,VI_v k2-> VB_v (k1 > k2)
| Sup_strict, VL_v k1, VL_v k2 -> VB_v (k1 > k2)
| Sup_strict, Tuple_v (a1,b1,c1),Tuple_v (a2,b2,c2) 
  ->let k1 = (a1,b1,c1) in let k2 = (a2,b2,c2) in VB_v (k1 > k2)
| Diff, VI_v k1,VI_v k2 -> VB_v (k1 <> k2) 
| Diff, VL_v k1, VL_v k2 -> VB_v (k1 <> k2)
 | Diff, Tuple_v (a1,b1,c1),Tuple_v (a2,b2,c2) 
  -> let k1 = (a1,b1,c1) in let k2 = (a2,b2,c2) in VB_v (k1 <> k2)
| Equal, VI_v k1,VI_v k2-> VB_v (k1 = k2) 
| Equal, VL_v k1, VL_v k2 -> VB_v (k1 = k2)
| Equal, Tuple_v (a1,b1,c1),Tuple_v (a2,b2,c2) 
  -> let k1 = (a1,b1,c1) in let k2 = (a2,b2,c2) in VB_v (k1 = k2)
|_ -> failwith "Erreur de typage"

(* valuation d'une expression en une valeur *)
let eval e : valeur = 

(*contient les variables et les fonctions*)
let global_dict = (Hashtbl.create 100) in
(*contient les valeurs des refs*)
let cases_memoires = Array.make 1000 (VI_v 0) in 
let case = ref 0 in 

(*gère les let ... ;; et les let ... in *)
let h = ref 0 in (* la hauteur dans l'expr *)
let inUsed = ref false in (* si 'in' a déjà été utilisé *)

(* update the state of the variables h, dotUsed, after the use of a 'in' inside expr*)
let update_in b = (* b is true iif let _ = _ ;; _*)
  if b && (!h > 0 || !inUsed) then raise (Bad_user "Wrong usage of ';;'");
  if not b && !h = 0 then 
    inUsed := true
in

let add_in_dict dict filtre = 
  (* on n'autorise une Var à n'être utilisée qu'une fois dans un motif *)
  List.iter ( fun (s1,v1) -> let count = ref 0 in (List.iter ( fun (s2,_) -> if s1 = s2 then incr count) filtre); 
                            if !count > 1 then raise (Bad_user "A variable is bound several times in this matching")
                            else Hashtbl.add dict s1 v1) filtre
in

let rec filter h (m : motif) (v : valeur) : ((string*valeur) list) = 
  match m with
  | Var_m(x) when x = "$_" -> if v = Unit_v then [] else raise (Bad_user "unapproved by Daniel") 
  | Var_m(x) -> if x <> "_" then [(x, v)] else []
  | Tuple_m(a,b,c,_) -> (
                    match v with
                    (*On utilise fold_left2, c'est super joli*)
                    |Tuple_v(x,y,z) -> (filter h a x)@(filter h b y)@(List.fold_left2 (fun acc x y -> (filter h x y)@acc) [] c z)
                    |_ -> affiche_valeur_expr v; raise (Not_Matching "is expected to be a Tuple")
                  )
  |List_m [] -> if v = VL_v [] then [] else raise (Not_Matching "v should be empty")

  (*On utilise "$" pour signaler la fin de la liste*)
  |List_m (a::[b]) when b = Var_m "$" -> (filter h a v)
  |List_m (a::b) -> 
    (match v with
    | VL_v (va::vb) -> (filter h a va)@(filter h (List_m b) (VL_v vb))
    | _ -> affiche_valeur_expr v; raise (Not_Matching "is expected to be a VL")
    )
  |_ -> 
    (match v with 
    | VI_v _ | VB_v _ | Unit_v -> let m_expr = Expr.motif_into_expr m in
                                  let v2 = eval_aux h m_expr in 
                                    if (compare_type v v2 = 0) then (affiche_expr m_expr; raise Conflicting_types)
                                    else if v = v2 then [] else (affiche_expr m_expr; raise (Not_Matching "Values not matching"))
    | _ -> affiche_motif_expr m; raise (Not_Matching "is expected to be a motif")
    )

(* On prend en parametre un dictionnaire local qui contient le contexte *)
and eval_aux (dict1 : (string , valeur) Hashtbl.t ) (e : expr) : valeur = 

  (*comme List.map mais on s'arrête dès qu'on lit une exception*)
  let list_map_except f l =
    let rec list_map_except_aux l =
      match l with
      |[] -> ([], None)
      |h::t -> let a = f h in 
                match a with
                |Exception_v(i) -> ([], Some(i))
                |_ -> let (tail, has_exception) = list_map_except_aux t in (a::tail, has_exception)
    in
    list_map_except_aux l
  in

  match e with
    |VI k -> VI_v k
    |VB b -> VB_v b
    |Unit -> Unit_v
    |Unraised_Exception e -> Unraised_Exception_v e
    | Var x -> (try (Hashtbl.find dict1 x) with e-> Printf.printf "%s not defined yet\n" x; raise e)
    | Expr_ref e1 -> 
      (match eval_aux dict1 e1 with
      | Exception_v(i) -> Exception_v(i)
      | VR_v v -> cases_memoires.(v)
      | _ -> Printf.printf "should be a ref\n"; raise (Bad_user "")
      )

    (*on ajoute la ref dans les cases mémoires*)
    | Ref(e1) -> incr case; let x = !case in cases_memoires.(x) <- (eval_aux dict1 e1); VR_v (x) (* Hirshkoff approved *)
    | Ref_alloc(x, e1) -> 
      (match (eval_aux dict1 x) with
        | VR_v k -> cases_memoires.(k) <- (eval_aux dict1 e1); Unit_v
        | _ -> raise (Bad_user "a ref var was expected")
      )
    | Binary_op (bin, e1, e2) -> (
                                  let v2 = eval_aux dict1 e2 in 
                                  match bin, v2 with
                                  |_, Exception_v(i) -> Exception_v(i)
                                  |Or, VB_v true -> VB_v true
                                  |And, VB_v false -> VB_v false
                                  | _ -> let v1 = eval_aux dict1 e1 in
                                          match v1 with
                                          |Exception_v(i) -> Exception_v(i)
                                          | _ -> binop_to_value_function bin v1 v2
                                  )
    | Neg(e1) -> 
      let v = eval_aux dict1 e1 in
      (match v with
      |Exception_v(i) -> Exception_v(i)
      | VB_v b -> VB_v (not b)
      |_ -> affiche_expr e1; raise (Bad_user "\n The user considered the above expr as a bool\n")
      )

    | If_then_else(e1, e2, e3) -> 
      let v1 = eval_aux dict1 e1 in
      (match v1 with
      |Exception_v(i) -> Exception_v(i)
      | VB_v k1 -> if k1 then eval_aux dict1 e2 else eval_aux dict1 e3
      |_ -> affiche_expr e1; raise (Bad_user "\n The user considered the above expr as a bool\n")
      )

    (*On retourne la liste pour traiter de droite à gauche*)
    | Tuple(e1, e2, e3,_) -> (
                            let (v_rev, has_exception) = list_map_except (fun x -> eval_aux dict1 x) (List.rev (e1::e2::e3)) in
                            let v = List.rev v_rev in 
                             match has_exception with
                              |Some(i) -> Exception_v(i)
                              |None -> 
                                match v with
                                |v1::v2::v3 -> Tuple_v(v1, v2, v3)
                                |_ -> raise (Bad_user "This expression is expected to be a Tuple" )                  
    )
          
    (* On utilise un filtre sur x*)
      | Let_in(x, e1, e2, b) ->  (
      update_in b;
      if b = false then incr h;
      let v1 = eval_aux dict1 e1 in
      match v1 with
      |Exception_v(i) -> Exception_v(i)
      |_ -> let filtre = filter dict1 x v1 in
            add_in_dict dict1 filtre;
            let v2 = eval_aux dict1 e2 in
            match v2 with
            |Exception_v(i) -> Exception_v(i)
            |_ -> List.iter (fun (s,_) -> Hashtbl.remove dict1 s) filtre;
                  if b = false then decr h;
                  v2)
      
      
    | Let_in_rec(f, a, e2, b) ->
      if f = "_" then raise (Bad_user "No '_' with rec..")
      else
      (
      match eval_aux dict1 a with 
      | Exception_v(i) -> Exception_v(i)
      | F_v (x,e1, dict2,_) ->    
        (
        update_in b;
        if b = false then incr h;
        (* vf est la fonction f dans lequel on ajoute vf (sa propre valeur) dans le dictionnaire *)
        let rec vf = F_v (x,e1,dict2, Some(f,vf)) in
        Hashtbl.add dict2 f vf; (* f est définit récursivement : on l'ajoute dans son propre dict *)
        Hashtbl.add dict1 f vf; (* on vient de faire un let _ in _ : on ajoute la var dans le dict *)
        let v2 = eval_aux dict1 e2 in 
        match v2 with
        | Exception_v(i) -> Exception_v(i)
        |_ -> Hashtbl.remove dict1 f;
              if b = false then decr h;
              v2
        )
      | _ -> affiche_expr a; raise (Bad_user "This variable is expected to be a Fun" )
      (* F string*expr*Hashtbl.t* Some *)
      ) 

    | App(e1, e2) -> (
        let v2 = eval_aux dict1 e2 in (*on ne teste pas si v2 est une exception car la fonction peut être un try ... with*)
        let v1 = eval_aux dict1 e1 in
              match v1 with
              |Exception_v(i) -> Exception_v(i)
              | F_v (x,e,f_dict,_) -> (
                    match v2 with
                    |Exception_v(i) -> Exception_v(i)
                    |_ -> (let filtre = filter f_dict (Var_m x) v2 in
                          add_in_dict f_dict filtre;
                          let v3 = eval_aux f_dict e in
                          match v3 with
                          |Exception_v(i) -> Exception_v(i)
                          |_ -> (List.iter (fun (s,_) -> Hashtbl.remove f_dict s) filtre;
                                v3))
              )

              | _ -> affiche_expr e1; raise (Bad_user "Is expected to be a fun")
            )

    | Fun(e1, e2) -> let dict2 = Hashtbl.copy dict1 in
      (match e1 with
      |Unit_m -> F_v ("$_", e2, dict2, None)
      |Var_m(x1) -> F_v (x1, e2,dict2, None) (* on ne construit pas la fonction!! *)

      (*On se ramène à un cas déjà traité*)
      |Tuple_m(e1_m, e2_m, e3_m,_) -> let c = gensym() in eval_aux dict1 (Fun(Var_m(c), Let_in(Tuple_m(e1_m, e2_m, e3_m,true), Var(c), e2, false)))
      |_ -> affiche_motif_expr e1; raise (Bad_user "This expression is expected to be a motif")
      )

    | PrInt(e1) -> 
      let v = eval_aux dict1 e1 in
      (match v with
      | (VI_v k) -> print_int k; print_newline(); VI_v k
      |_ -> affiche_expr (PrInt e1); affiche_valeur_expr v; raise (Bad_user "PrInt is expecting an int"))
    

    (*On attrape l'exception s'il y en a une*)
    | Try_with(e1, e2, e3) -> 
      let v = eval_aux dict1 e1 in
      (match v with
      | Exception_v(i) -> (
        (* e2 est un motif, il ne peut pas générer d'exceptions 
          càd que l'exception Not_Matching  sert uniquement dans l'intérêt de
          la fonction erreur. Elles ne peuvent venir de e3. 
          Not_matching  *)
        try eval_aux dict1 (Let_in(e2, VI i, e3, false))
        with Not_Matching _ -> Exception_v(i) 
        )
      | _ -> v
      )

      (*on utilise le symbole "$" pour signifier la fin d'une liste*)
    | List l -> 
      let rec aux_liste q = match q with
        | [] -> [] 
        | a::[b] when b = Var "$" -> (match eval_aux dict1 a with | VL_v vl -> vl | _ -> raise (Bad_user "list expected"))
        | a::q -> match aux_liste q with 
          | [ Exception_v i] -> [Exception_v i]
          | auxq -> match eval_aux dict1 a with Exception_v i -> [Exception_v i] | ev_a -> ev_a::auxq
      in (match aux_liste l with [Exception_v i] -> Exception_v i | auxl -> VL_v auxl)
      
    | Match_with (e1,(m,e2)::l) -> 
      let v1 = eval_aux dict1 e1 in 
      (try 
        let filtre = filter dict1 m v1 in (* Ici peut survenir une erreur, si mauvais motif*)
        add_in_dict dict1 filtre;
        let v2 = eval_aux dict1 e2 in 
        List.iter (fun (s,_) -> Hashtbl.remove dict1 s) filtre;
        v2
      with  | Not_Matching _ -> eval_aux dict1 (Match_with (e1,l)) 
            | Conflicting_types -> raise (Bad_user "Conflicting_types")
      )
    | Match_with (_,[]) -> raise (Bad_user "Case unmatched")

    (*On traduit Fun_match en Match_with*)
    | Fun_match e1 -> let c = gensym() in eval_aux dict1 (Fun(Var_m(c), Match_with(Var(c), e1)))
    | Raise(e1) -> 
      let v1 = eval_aux dict1 e1 in
      (match v1 with
      |Exception_v(i) -> Exception_v(i)
      | (Unraised_Exception_v e2) -> (let v2 = eval_aux dict1 e2 in
                                    match v2 with
                                    |VI_v k -> Exception_v(k)
                                    |_ -> affiche_valeur_expr (Unraised_Exception_v e2); affiche_valeur_expr v2; raise (Bad_user "E is expecting an int"))
      |_ -> affiche_expr (Raise e1); affiche_valeur_expr v1; raise (Bad_user "Raise is expecting an exception"))




  in 
  let eval = eval_aux global_dict e in 
  match eval with
  |Exception_v(i) -> raise (Exception_val i)
  |_ -> eval