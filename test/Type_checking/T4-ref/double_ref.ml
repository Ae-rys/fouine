let k = ref 0 in
let j = ref k in
prInt !(if true then k else ref 1)

