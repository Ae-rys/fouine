let l = 1::2::[3; 4;5;] in 
match l with 
| a::b::c::d -> c 
| _ -> 0 

