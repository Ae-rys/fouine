let reverse list =
  let rec reverse_aux acc list =
    match list with
    |[] -> acc
    |h::t -> reverse_aux (h::acc) t
  in
  reverse_aux [] list
in

let split_list list k =
  let rec split_list_aux list t_acc remaining = 
    match remaining, list with 
    |0, _ -> (reverse t_acc, list)
    |_, [] -> raise (E 0)
    |k, h::t -> split_list_aux t (h::t_acc) (k-1) 
  in
  split_list_aux list [] k
in

split_list [1;2;3;4] 2