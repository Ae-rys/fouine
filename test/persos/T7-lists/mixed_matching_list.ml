prInt(
let l = [0;1;2] in match l with 
| [a] -> a 
| a::[b;c] -> b 
| _ -> 0
)