let x = ref (fun x -> x) in 
let k1 = !x 1 in 
x := (let rec f x = if x = 0 then 0 else 2 + (f (x-1)) in f);
let k2 = if !x 2 = 4 then 1 else 0 in
k1 * k2  