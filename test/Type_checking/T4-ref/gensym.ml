let gensym =
  let counter = ref 0 in
  fun () ->
    counter := !counter + 1;
    !counter
  in
  gensym ();
  gensym ();
  prInt (gensym ())