let rec f l = match l with
  | []   -> 0
  | h::q -> prInt (1 + f q)
in let l = [1;2;3;4;5] in f l