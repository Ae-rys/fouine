let rec map f l =
  match l with
  | [] -> []
  | x :: xs -> f x :: map f xs
in 
let rec list_length l = match l with [] -> 0 | _::q -> 1 + list_length q in 

let lll = [[1;2]; [3]; []; [4;5;6]] in

let len_list = map list_length lll in len_list