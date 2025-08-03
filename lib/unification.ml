open Expr
exception TypeRecursion

(* On créé un nouveau type pour pouvoir jouer avec des pointeurs *)
type ceq = 
  | Var_ceq of  string*(ceq option) ref (* c'est la seule chose qui change avec t, le string est le nom de la variable. *)
  | VI_ceq | VB_ceq | Unit_ceq 
  | Unraised_Exception_ceq of ceq 
  | Fun_ceq of ceq*ceq
  | Ref_ceq of ceq 
  | Tuple_ceq of ceq*ceq*ceq list 
  | List_ceq of ceq 
  | Exception_ceq of ceq 

  let rec print_type (tt : t) : unit =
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

let unify2 (pb:problem_extended) = 
  (* On associe les variables du problème à des pointeurs. *)
  let (dict0 :  (string,ceq) Hashtbl.t ) = Hashtbl.create 100 in 

  (* Etant donné une classe d'équivalence, donne son représentant. *)
  (*  X1 -> X1 *)
  let rec repr (t: ceq) = match t with
    | Var_ceq (_,x) when !x <> None -> repr (Option.get !x)
    | _ -> t 
  in

  (* fonction auxiliaire bijective t -> ceq *)
  let rec change (t : t) : ceq  = match t with 
  | Var_t x when Hashtbl.mem dict0 x -> Hashtbl.find dict0 x (* C'est une histoire de pointeur !*)
  | Var_t x -> let a = Var_ceq (x,ref None) in Hashtbl.add dict0 x a; a

  (* Le reste est initéressant *)
  | VI_t -> VI_ceq
  | VB_t -> VB_ceq
  | Unit_t -> Unit_ceq
  | Unraised_Exception_t t -> Unraised_Exception_ceq (change t)
  | Fun_t (a,b) -> Fun_ceq (change a, change b)

  | Ref_t t -> Ref_ceq (change t)
  | Tuple_t (a,b,l) -> Tuple_ceq (change a, change b, List.map change l)
  | List_t t -> List_ceq (change t)
  | Exception_t t -> Exception_ceq (change t)
  in

  (* Fonction bijective ceq -> t
  On prends en entrée ll, la liste des variables que l'on a déjà rencontré
  Pour pouvoir check si il y a un TypeRecursion. /!\ On n'utilise pas la fonction auxiliaire repr *)
  let get_type (t :ceq) : t = 
    (* X1 : list X1 *)
    let rec aux_get_type ll t = match t with 
    | Var_ceq (sx, x) when Option.is_some (!x) && List.for_all (fun y -> sx <>y) ll -> aux_get_type (sx::ll) (Option.get !x)
    | Var_ceq (sx, x) when Option.is_none (!x) && List.for_all (fun y -> sx <>y) ll -> Var_t sx

    (* Les autres cas sont triviaux *)
    | VB_ceq -> VB_t | VI_ceq -> VI_t | Unit_ceq -> Unit_t 
    | Unraised_Exception_ceq t -> Unraised_Exception_t (aux_get_type ll t)
    | Fun_ceq (a,b) -> Fun_t (aux_get_type ll a, aux_get_type ll b)
    | Ref_ceq t -> Ref_t (aux_get_type ll t)
    | Tuple_ceq (a,b,l) -> Tuple_t (aux_get_type ll a, aux_get_type ll b, List.map (aux_get_type ll) l)
    | List_ceq t -> List_t (aux_get_type ll t)
    | Exception_ceq t -> (aux_get_type ll t)
    | Var_ceq (_,_) -> raise TypeRecursion
    in 
    match t with 
      | Var_ceq (sx,x) ->  if t == repr t  then Var_t sx else aux_get_type [sx] (Option.get !x)
      | _ -> aux_get_type [] t
  in

  (* C'est la fonction auxiliaire principale, la méthode utilisée est cell du TP3-partie 2 de Th-prog*)
  let rec aux_unify2 l = match l with 
    | [] -> ()
    (* Une exception n'a pas besoin de vérifier de contraintes de types. *)
    | (Exception_ceq _, _)::q | ( _, Exception_ceq _)::q -> aux_unify2 q 
    | (t1,t2)::q when (repr t1 == repr t2) -> aux_unify2 q

    (* C'est le seul cas intéressant *) (* X1 : X2; X2 : X1*)
    | (Var_ceq (sx,x), t)::q | (t, Var_ceq (sx,x))::q -> 
      if Option.is_none (!x) then (x := Some (repr t); aux_unify2 q) 
                                          else aux_unify2 ((repr (Var_ceq (sx,x)), t)::q) 

    (* Les autres cas sont triviaux*)
    | (VI_ceq, VI_ceq)::q | (VB_ceq, VB_ceq)::q | (Unit_ceq, Unit_ceq)::q -> aux_unify2 q
    | (Ref_ceq a, Ref_ceq b)::q | (List_ceq a, List_ceq b):: q | (Unraised_Exception_ceq a, Unraised_Exception_ceq b)::q 
      -> aux_unify2 ((a,b)::q)

    | (Fun_ceq (a,b), Fun_ceq (c,d))::q -> aux_unify2 ((a,c)::(b,d)::q)

    (* Dans le cas où un tuple est un motif, l'un peut être plus long que l'autre. On fait attention à ca avec aux_tuple*)
    | (Tuple_ceq (a,b,l1), Tuple_ceq (c,d,l2))::q ->  
      let rec aux_tuple l1 l2 = (match l1,l2 with
          | [],_ | _, [] -> failwith "Impossible case"
          | [e],(a::b::q) | (a::b::q),[e] -> [ e , Tuple_ceq (a,b,q)]
          | [e1],[e2] -> [(e1 , e2)]
          | (a::q1), (b::q2) -> (a,b)::(aux_tuple q1 q2)
          )
        in aux_unify2 ((aux_tuple (a::b::l1) (c::d::l2))@q)
    | (t1,t2)::_ ->print_type (get_type t1); print_string "!="; print_type (get_type t2); print_newline (); failwith "Wrong structure types."
  in

  (* unify2 renvoie un problem_extended de la forme (Xi : type Xi), on se munit des variables du problème *)
  let rec get_vars t = match t with 
    | Var_t x -> [x] 
    | Fun_t (a,b) -> get_vars a @ get_vars b 
    | Tuple_t (a,b,l) -> List.fold_left (fun acc e -> get_vars e @ acc) [] (a::b::l)
    | Ref_t a -> get_vars a
    | List_t a -> get_vars a 
    | Unraised_Exception_t a -> get_vars a
    | _ -> [] 
  in 
  let l_vars = List.sort_uniq (fun a b -> if a<b then 1 else if a=b then 0 else -1) 
  (get_vars (snd pb) @ (List.fold_left (fun acc (t1,t2) -> (get_vars t1)@(get_vars t2)@acc) [] (fst pb))) in 

  (* on transforme le problème*)
  let l = List.map (fun (a,b) -> change a, change b) (fst pb) in 
  (* on résouts le problème *)
  aux_unify2 l;

  (* on trifouille pour avoir une sortie de forme décente. *)
  let l3 = List.map (fun x ->(Var_t x, get_type (try Hashtbl.find dict0 x with _ -> Var_ceq (x, ref None)))) l_vars in 
  (l3, get_type ( change (snd pb))) 


(* Implémentation naïve de Unify, elle ne sera pas commenté (les deux implémentations sons similaires) *)
let rec appear x t = match t with 
  | Var_t y when x = y -> true
  | Fun_t (a,b) -> appear x a || appear x b 
  | Tuple_t (a,b,l) -> List.exists (appear x) (a::b::l)
  | Ref_t t -> appear x t 
  | Unraised_Exception_t t -> appear x t 
  | List_t l -> (appear x) l
  | _ -> false 

let rec replace x tx t = match t with 
  | Var_t y when x = y -> tx
  | Fun_t (a,b) -> Fun_t (replace x tx a, replace x tx b)
  | Tuple_t (a,b,l) -> Tuple_t (replace x tx a, replace x tx b, List.map (replace x tx) l)
  | Ref_t t -> Ref_t (replace x tx t)
  | Unraised_Exception_t t -> Unraised_Exception_t (replace x tx t)
  | List_t l -> List_t (replace x tx l)
  | _ -> t

let unify (pb:problem_extended ) = 
  let l,s = pb in 
  let dict0 = Hashtbl.create 100 in

  let rec aux_unify l = match l with 
    | [] -> ()
    | (t1,t2)::q ->
      (match t1,t2 with
      | Var_t x, Var_t y when x = y -> aux_unify q
      | Var_t x,_ when appear x t2 -> print_type t1; Printf.printf " = "; print_type t2; print_newline(); failwith "Unify failed1" 
      | _, Var_t x when appear x t1 -> print_type t1; Printf.printf " -> "; failwith "Unify failed3"

      | _,Var_t x -> Hashtbl.add dict0 x t1; aux_unify (List.map (fun (a,b)-> (replace x t1 a, replace x t1 b)) q)
      | Var_t x,_ -> Hashtbl.add dict0 x t2; aux_unify (List.map (fun (a,b)-> (replace x t2 a, replace x t2 b)) q)
      | Unit_t, Unit_t | VB_t, VB_t | VI_t, VI_t -> aux_unify q 
      | Fun_t (a,b), Fun_t (c,d) -> aux_unify ((a,c)::(b,d)::q)

      | Tuple_t (a,b,l1),Tuple_t (c,d,l2) -> 
        let rec aux l1 l2 = (match l1,l2 with
          | [],_ | _, [] -> failwith "Impossible case"
          | [e],(a::b::q) | (a::b::q),[e] -> [(e , Tuple_t (a,b,q))]
          | [e1],[e2] -> [(e1 , e2)]
          | (a::q1), (b::q2) -> (a,b)::(aux q1 q2)
          )
        in aux_unify ((aux (a::b::l1) (c::d::l2))@q)
      | Ref_t a, Ref_t b -> aux_unify ((a,b)::q)
      | List_t l1, List_t l2 -> aux_unify ((l1,l2)::q)
      | Unraised_Exception_t a, Unraised_Exception_t b -> aux_unify ((a,b)::q)
      | _, _ -> print_type t1;Printf.printf " != "; print_type t2; print_newline ();failwith "Unify failed2"
      )
  
  in let rec get_type t = match t with (* X1 *)
    | Var_t x when Hashtbl.mem dict0 x -> get_type (Hashtbl.find dict0 x) 
    | Fun_t (a,b) -> Fun_t (get_type a, get_type b)
    | Tuple_t (a,b,l) -> Tuple_t (get_type a, get_type b, List.map get_type l)
    | Ref_t a -> Ref_t (get_type a)
    | List_t a -> List_t (get_type a)
    | Unraised_Exception_t a -> Unraised_Exception_t (get_type a)
    | _ -> t 
    
  in let rec get_vars t = match t with 
    | Var_t x -> [x] 
    | Fun_t (a,b) -> get_vars a @ get_vars b 
    | Tuple_t (a,b,l) -> List.fold_left (fun acc e -> get_vars e @ acc) [] (a::b::l)
    | Ref_t a -> get_vars a
    | List_t a -> get_vars a 
    | Unraised_Exception_t a -> get_vars a
    | _ -> [] 
  in 
  
  aux_unify l;
  let vars = List.sort_uniq (fun a b -> if a>b then 1 else if a=b then 0 else -1) (List.fold_left (fun acc (t1,t2) -> get_vars t1 @ get_vars t2 @ acc) [] l) in
  (List.map (fun x -> Var_t x,get_type (Var_t x)) vars, get_type s)


