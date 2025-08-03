

let x = ref 0 in let y = ref 1 in 
( if true then x else y) := 1; !x