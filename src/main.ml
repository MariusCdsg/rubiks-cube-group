

open Utils
open Exp
open Permutations
open Cube3
open Cuben


let calculer_exporter n = 
  let batch_size = 10000 in 
  let t_debut = Sys.time () in

  let nom_fichier = Printf.sprintf "../exports/resultatsn%d.txt" n in 
  let oc = open_out_gen [Open_creat; Open_append] 0o666 nom_fichier in 

  let t0 = int_of_float (Unix.time ()) in
  Random.init t0;
  Printf.fprintf oc "#debut calcul : n=%d, seed = t0 = %d, batch_size = %d\n#n, order\n%!" n t0 batch_size;
  for i = 0 to batch_size - 1  do 
    
    let cube_random = cuben_quick_valide n  in
    let order_cube = cuben_quick_order cube_random in 
    Printf.fprintf oc "%d,%d\n" n order_cube;
    ()
  done;
  flush oc;
  let t1 = Sys.time () in
  Printf.eprintf "Fin calcul pour n = %d : %.3f s\n%!" n (t1 -. t_debut);
  ()


let ajouter_calculs nb_bach n  = 
  for i = 0 to nb_bach - 1 do
    calculer_exporter n;
    Printf.eprintf "iteration i=%d, temps total %f%!\n" i (Sys.time ());
  done

    
let export_cycles n = 
  let batch_size = 10000 in 
  let t_debut = Sys.time () in

  let nom_fichier = Printf.sprintf "../exports/cyclesn%d.txt" n in 
  let oc = open_out_gen [Open_creat; Open_append] 0o666 nom_fichier in 

  let t0 = int_of_float (Unix.time ()) in
  Random.init t0;
  Printf.fprintf oc "#debut calcul des cycles et ordre : n=%d, seed = t0 = %d, batch_size = %d\n#n, order, [famille coins], [famille aretes]\n%!" n t0 batch_size;

  for i = 0 to batch_size - 1  do 
    
    assert (n=3);
    let cube_random = Cube3.cube_uniforme_valide () in
    let order_cube = Cube3.cube_order cube_random in 

    Printf.fprintf oc "%d,%d" n order_cube;
    let ecriture p = 
      let f_p = permutation_family p in  
      let string_family =  "[" ^ String.concat "; " (List.map string_of_int f_p) ^ "]" in
      Printf.fprintf oc ",%s" string_family;
      ()

    in
    ecriture cube_random.cp;
    ecriture cube_random.ep;
    
    Printf.fprintf oc "\n";

    ()
  done;
  flush oc;
  let t1 = Sys.time () in
  Printf.eprintf "Fin calcul pour n = %d : %.3f s\n%!" n (t1 -. t_debut);
  ()

let iterations_cycles n k = 
  for i = 0 to k-1 do
    export_cycles n;
    Printf.eprintf "iteration i=%d, temps total %f%!\n" i (Sys.time ());
  done;
  ()
