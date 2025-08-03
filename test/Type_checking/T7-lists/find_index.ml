
let rec find_index list k acc =
  match list with
  |[] -> acc
  |h::t -> if h > k then acc else (find_index t k (acc+1))
in
()