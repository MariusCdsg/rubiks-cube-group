
open Utils
open Exp
open Permutations
open Cube3
open Cuben


let tester_exp () = 
  prerr_string "test exp\n";
  assert (cube_exp (cube_neutre ()) 671000 = cube_neutre ());
  ()


let test_order () = 
  prerr_string "test order\n";

  assert (cube_order (cube_neutre()) = 1);
  assert (permutation_order [||] = 1);
  assert(permutation_order [|1;0|] = 2);
  assert(permutation_order [|2; 0; 1|] = 3);
  assert(permutation_order [|3; 0; 1; 2;|] = 4);

  for i = 0 to 30 do
    let p_random = permutation_uniforme i in 
    assert (permutation_order p_random = permutation_order_cycles p_random);
    ()
  done;
  ()


let tester_mouvements_et_orders () = 
  prerr_string "début test mouvements\n";

  assert (cube_produit (cube_mouvement 'U') (cube_prime 'U') = cube_neutre ());
  assert (cube_produit (cube_mouvement 'R') (cube_prime 'R') = cube_neutre ());
  assert (cube_order (cube_double 'U') = 2);
  assert (cube_order (cube_double 'R') = 2);


  let neutre = cube_neutre () in 
  let rruu = cube_produit (cube_double 'U') (cube_double 'R') in
  assert (cube_order rruu = 6);
  let ru' = cube_produit (cube_mouvement 'R') (cube_prime 'U') in 
  assert (cube_order ru' = 63);

  
  Array.iter 
    (fun n1 -> 
    let n1n1 = cube_double n1 in 
    assert (cube_order n1n1 = 2);
    let n1' = cube_prime n1 in 
    assert (cube_order n1' = 4);
    assert (cube_order (cube_mouvement n1) = 4);
    assert (cube_produit (cube_mouvement n1) n1' = cube_neutre ());

    Array.iter 
      (fun n2 -> 
        let sexy_move = iterations_fonction cube_produit 
          [cube_mouvement n1; cube_mouvement n2;
          cube_prime n1; cube_prime n2] in 

          let order_s = cube_order sexy_move in 

          let sn1 = String.make 1 n1 in 
          let sn2 = String.make 1 n2 in 
          let string_sexy = sn1 ^ " " ^ sn2 ^ " " ^ sn1 ^ "\' " ^ sn2 ^ "'" in
          assert (cube_decoder  string_sexy = sexy_move);

          if sexy_move <> neutre then begin
            assert (order_s = 6);
            let n1n2 = cube_decoder (sn1 ^ " " ^ sn2) in 
            assert (cube_order n1n2 = 105);
            let n1n2' = cube_decoder (sn1 ^ " " ^ sn2 ^ "'") in 
            assert (cube_order n1n2' = 63);
            ()
          end
      )
      (mouvements_notation ())
    )
    (mouvements_notation ());
    ()


let tester_sequences () = 


  Printf.eprintf "début test sequences\n";


  let t_perm = cube_decoder "R U R' U' R' F R2 U' R' U' R U R' F'" in
  assert (cube_order t_perm = 2);
  let commutateur = cube_decoder "R' D' R U R' D R U'" in 
  assert (cube_order commutateur = 3);

  let max_order = cube_decoder "R U2 D' B D'" in 
  
  assert (cube_order max_order = 1260);

  (* let seq_arbitraire = cube_decoder "R U R' U R U2 R'" in *)
   (* Printf.printf "order %d  " (cube_order seq_arbitraire); *)
  ()


let tests_aleatoires_utils () = 
  prerr_string "début aleatoire utils\n";
  for i = 0 to 100 do
    let nb_random = randint_range 3 8 in
    (* prerr_int nb_random; *)
    assert (nb_random >= 3 && nb_random < 8);
  done;
  ()


let tests_mouvements_aleatoires () = 
  prerr_string "début test mouvements aléatoires\n";
  for i = 0 to 100 do
    let nb_mouvements = randint_range 2 100 in if nb_mouvements > 2 then begin
    let liste_elementaires = List.map (fun i_m -> (cube_tab_mouvements ()).(i_m)) (Array.to_list (array_uniforme 6 nb_mouvements)) in
    let melange_aleatoire = iterations_fonction cube_produit liste_elementaires in 
    assert(est_correct melange_aleatoire);
    assert(cube_order melange_aleatoire <= 1260);

    let autre_melange_aleatoire = cube_uniforme_valide () in 
    assert (est_correct autre_melange_aleatoire);
    assert (cube_order autre_melange_aleatoire <= 1260);
    assert (est_correct (cube_produit melange_aleatoire autre_melange_aleatoire))
    end
  done;
  ()


let tests_longs () = 
  prerr_string "\nTests longs et aleatoires : \n";
  tests_aleatoires_utils ();
  tests_mouvements_aleatoires ();
  
  ()


let tester_tous_les_fichiers () = 
  prerr_string "Test de tous les fichiers. \n";
  tester_utils ();
  tester_permutations ();
  tester_cube3 ();
  tester_cuben ();
  ()



let _ = 
  tester_tous_les_fichiers ();
  Printf.eprintf "\n\n";
  tester_exp ();
  test_order ();
  tester_mouvements_et_orders ();
  tester_sequences ();
  tests_longs ();
  ()
