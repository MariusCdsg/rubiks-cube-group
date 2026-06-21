

type cube3 = {
  ep : int array;
  eo : int array;
  cp : int array;
  co : int array;
}

open Permutations
open Utils

let est_size_correcte c =
  Array.length c.eo = 12
  && Array.length c.ep = 12
  && Array.length c.cp = 8
  && Array.length c.co = 8

let est_elements_corrects c =
  Array.for_all (fun x -> x >= 0 && x <= 1) c.eo
  && Array.for_all (fun x -> x >= 0 && x <= 2) c.co
  && permutation_est_bijective c.cp
  && permutation_est_bijective c.ep

let is_reachable c =
  modulo (Array.fold_left ( + ) 0 c.co) 3 = 0
  && modulo (Array.fold_left ( + ) 0 c.eo) 2 = 0
  && permutation_signature c.cp = permutation_signature c.ep

let est_correct c =
  est_size_correcte c
  && est_elements_corrects c
  && is_reachable c

let cube_uniforme_non_valide () =
  {
    ep = permutation_uniforme 12;
    eo = array_uniforme 2 12;
    cp = permutation_uniforme 8;
    co = array_uniforme 3 8;
  }

exception Trouve_cube of cube3

let cube_uniforme_valide () =
  try
    while true do
      let essai = cube_uniforme_non_valide () in
      if is_reachable essai then raise (Trouve_cube essai)
    done;
    failwith "impossible"
  with
  | Trouve_cube c -> c

let cube_produit a2 a1 =
  (* produit des cube a1 et a2. note a1a2 en notation cube *)
  let cp3 = permutation_composition a1.cp a2.cp in
  let co3 = vecteur_addition a1.co (action a1.cp a2.co) 3 in
  let ep3 = permutation_composition a1.ep a2.ep in
  let eo3 = vecteur_addition a1.eo (action a1.ep a2.eo) 2 in
  {
    ep = ep3;
    eo = eo3;
    cp = cp3;
    co = co3;
  }

let cube_neutre () =
  (* rubiks cube 333 resolu *)
  {
    ep = permutation_neutre 12;
    eo = Array.make 12 0;
    cp = permutation_neutre 8;
    co = Array.make 8 0;
  }

let print_cube c =
  Printf.eprintf "\n\nep : ";
  print_array c.ep;
  Printf.eprintf "eo : ";
  print_array c.eo;
  Printf.eprintf "cp : ";
  print_array c.cp;
  Printf.eprintf "co : ";
  print_array c.co;
  prerr_newline ()

let cube_exp cube k = Exp.exp_rapide cube_produit (cube_neutre ()) cube k
let cube_order c = Exp.order_naif cube_produit (cube_neutre ()) c

let cube_mouvement c =
  (* abcduvwx coins en speffz, abcdfjtruvwx aretes.
     orientation blanc vert...
     orientation des coins :
     nombre de rotation qu'on a du faire pour matcher les blancs/jaunes
     pour le coins de l'emplacement après le mouvement
  *)
  match c with
  | 'U' ->
      {
        ep = [| 1; 2; 3; 0; 4; 5; 6; 7; 8; 9; 10; 11 |];
        eo = [| 0; 0; 0; 0; 0; 0; 0; 0; 0; 0; 0; 0 |];
        cp = [| 1; 2; 3; 0; 4; 5; 6; 7 |];
        co = [| 0; 0; 0; 0; 0; 0; 0; 0 |];
      }
  | 'R' ->
      {
        ep = [| 0; 6; 2; 3; 4; 1; 9; 7; 8; 5; 10; 11 |];
        eo = [| 0; 0; 0; 0; 0; 0; 0; 0; 0; 0; 0; 0 |];
        cp = [| 0; 6; 1; 3; 4; 2; 5; 7 |];
        co = [| 0; 1; 2; 0; 0; 1; 2; 0 |];
      }
  | 'D' ->
      {
        ep = [| 0; 1; 2; 3; 4; 5; 6; 7; 9; 10; 11; 8 |];
        eo = [| 0; 0; 0; 0; 0; 0; 0; 0; 0; 0; 0; 0 |];
        cp = [| 0; 1; 2; 3; 5; 6; 7; 4 |];
        co = [| 0; 0; 0; 0; 0; 0; 0; 0 |];
      }
  | 'F' ->
      {
        ep = [| 0; 1; 5; 3; 2; 8; 6; 7; 4; 9; 10; 11 |];
        eo = [| 0; 0; 1; 0; 1; 1; 0; 0; 1; 0; 0; 0 |];
        cp = [| 0; 1; 5; 2; 3; 4; 6; 7 |];
        co = [| 0; 0; 1; 2; 1; 2; 0; 0 |];
      }
  | 'B' ->
      {
        ep = [| 7; 1; 2; 3; 4; 5; 0; 10; 8; 9; 6; 11 |];
        eo = [| 1; 0; 0; 0; 0; 0; 1; 1; 0; 0; 1; 0 |];
        cp = [| 7; 0; 2; 3; 4; 5; 1; 6 |];
        co = [| 1; 2; 0; 0; 0; 0; 1; 2 |];
      }
  | 'L' ->
      {
        ep = [| 0; 1; 2; 4; 11; 5; 6; 3; 8; 9; 10; 7 |];
        eo = [| 0; 0; 0; 0; 0; 0; 0; 0; 0; 0; 0; 0 |];
        cp = [| 3; 1; 2; 4; 7; 5; 6; 0 |];
        co = [| 2; 0; 0; 1; 2; 0; 0; 1 |];
      }
  | _ -> failwith "Mouvement non reconnu"

let cube_double c =
  cube_produit (cube_mouvement c) (cube_mouvement c)

let cube_prime c =
  cube_produit (cube_double c) (cube_mouvement c)

let cube_tab_mouvements () =
  [|
    cube_mouvement 'U';
    cube_mouvement 'D';
    cube_mouvement 'F';
    cube_mouvement 'B';
    cube_mouvement 'R';
    cube_mouvement 'L';
  |]

let mouvements_notation () =
  [| 'U'; 'D'; 'F'; 'B'; 'R'; 'L' |]

let cube_decoder t =
  (* t decrit un aglorithme en notation cube AVEC ESPACE, renvoie son nombre *)
  (* par exemple R U R' U2 et de gauche a droite (R en premier) *)
  let separe = String.split_on_char ' ' t in
  List.fold_left
    (fun precedent lettres ->
      let mouvement =
        if String.length lettres = 2 && String.get lettres 1 = '2' then
          cube_double (String.get lettres 0)
        else if String.length lettres = 2 && String.get lettres 1 = '\'' then
          cube_prime (String.get lettres 0)
        else if String.length lettres = 1 then
          cube_mouvement (String.get lettres 0)
        else
          failwith
            "erreur decodage de la séquence\n (elle est vide ? ou il manque un espace ?)"
      in
      cube_produit precedent mouvement)
    (cube_neutre ())
    separe

let tester_cube3 () =
  (* uniquement les fonctions de validité *)
  Printf.eprintf "%s" "début test cube3\n";
  assert (cube_produit (cube_neutre ()) (cube_neutre ()) = cube_neutre ());
  assert (est_correct (cube_neutre ()));
  Array.iter (fun m -> assert (est_correct m)) (cube_tab_mouvements ());
  ()

  