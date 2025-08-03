let r = ref (fun x -> x) in
r := (fun x -> x + 1);
(!r) true
