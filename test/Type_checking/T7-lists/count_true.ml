let l = [(true, false); (false, false); (true, true)] in 

let rec count_true l =
  match l with
  | [] -> 0
  | (x, y) :: xs ->
    (if x then 1 else 0) + (if y then 1 else 0) + count_true xs
in 
let c = count_true l in prInt c