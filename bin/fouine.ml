open Lib
open Affichage
open Eval
open Contraintes
open Contraintes_poly
open Unification

(*Ceci est une fouine*)

   (* "incantations" qu'il n'est pas necessaire de comprendre dans un premier
   temps : on recupere l'entree, dans un fichier ou sur le clavier *)
let nom_fichier = ref ""

let recupere_entree () =
  let optlist = [
    ("-debug", Arg.Set debug, "Active le mode de debuggage" );
    ("-showsrc", Arg.Set showsrc, "Affiche le code source estimé");
    ("-showtypes", Arg.Set showtypes, "Affiche les types des variables de surface");
    ("-notypes", Arg.Set notypes, "Interprète directement le programme, sans faire attention au typage");
    ("-monotype", Arg.Set monotype, "Typage monotype");
  ] in

  let usage = "Bienvenue a bord." in  (* message d'accueil, option -help *)

  Arg.parse (* ci-dessous les 3 arguments de Arg.parse : *)
    optlist (* la liste des options definie plus haut *)

    (fun s -> nom_fichier := s) (* la fonction a declencher lorsqu'on recupere un string qui n'est pas une option : ici c'est le nom du fichier, et on stocke cette information dans la reference nom_fichier *)
    usage; (* le message d'accueil *)
  try
    let where_from = match !nom_fichier with
      | "" -> stdin
      | s -> open_in s in
    let lexbuf = Lexing.from_channel where_from in
    let parse () = Parser.main Lexer.token lexbuf in
    parse () 
  with e -> (Printf.printf "probleme de saisie\n"; raise e)
  (* le traitement d'une expression en entree *)   
let execute e =
  begin

    if !notypes then (
      try let _ = eval e in if !debug then print_newline() else ()
      with Lib.Eval.Exception_val i -> raise (Lib.Eval.Exception_val i)
         (*Printf.printf "Exception : E %d" i; if !debug then print_newline()*)  (* on evalue e *)
    )else(

    if !debug || !showsrc then 
      (      
      print_string "Affichage du code source : ---------------------------------------";
      print_newline();
      print_newline ();
      affiche_source e;
      print_newline()
      );

    if !debug then
      (
        print_newline();
        print_newline();
        print_string "Affichage du code parenthésé : -----------------------------------";
        print_newline();
        print_newline ();
        affiche_expr e; (* on affiche e *)
        print_newline();
        print_newline();
        print_newline();
      );

    if !debug then(
        print_string "Affichage des contraintes : ---------------------------------------";
        print_newline();
        print_newline ();
        if !monotype then print_problem (fst (expr_to_problem e )) else print_problem (fst (expr_to_problem_poly e));
        print_newline ();
      );

    let (problem_ext_mono, types_to_show_mono) = expr_to_problem e in
    let (problem_ext_poly, types_to_show_poly) = expr_to_problem_poly e in

    let sols = if !monotype then unify2 problem_ext_mono else unify2 problem_ext_poly in 

    if !debug then(
        print_string "Affichage de l'unification : ---------------------------------------";
        print_newline();
        print_newline(); 
        print_problem sols;
        print_newline();
        print_string "Affichage des types : -----------------------------------";
        print_newline();
        print_newline ();
        if !monotype then affiche_types sols types_to_show_mono else affiche_types_poly sols types_to_show_poly;
        print_newline();
        print_newline();
        print_string "Affichage de la sortie : -----------------------------------------";
        print_newline();
        print_newline()
      );
    if !showtypes && (not !debug) then
      (
        print_newline();
        print_newline();
        print_string "Affichage des types : -----------------------------------";
        print_newline();
        print_newline ();
        if !monotype then affiche_types sols types_to_show_mono else affiche_types_poly sols types_to_show_poly;
        print_newline();
        print_newline();
        print_newline();
        print_string "Affichage de la sortie : -----------------------------------------";
        print_newline();
        print_newline()
      );
    if (not !showsrc) && (not !showtypes) then
      (
      let _ = eval e in () (* on evalue e *)
      )
    )
  end

(* la fonction principale *)
let run () =
  try
      let saisie = recupere_entree () in
    execute saisie; flush stdout
  with e -> raise e  (* <-- en cas d'exception *)

let _ = run ()