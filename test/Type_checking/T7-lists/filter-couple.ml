let rec filter p l =
  match l with
  | [] -> []
  | x :: xs -> if p x then x :: filter p xs else filter p xs
in 
let rec list_length l = match l with [] -> 0 | _::q -> 1 + list_length q in 

let pairs = [(1, true); (2, false); (3, true)] in

let filtered = filter (fun (x, b) -> b) pairs in
prInt (list_length filtered)
