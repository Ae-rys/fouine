let a = ref 1 in

! (let x = true in if x then a else ref 0)