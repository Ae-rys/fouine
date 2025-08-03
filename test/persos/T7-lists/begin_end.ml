let x = match () with () -> 1 in 
let y = match begin end with (()) -> 1 in 
prInt ( x*y )