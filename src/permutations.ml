
type permutation = int array
  
open Utils


let permutation_composition p1 p2 = 
  (* p1 ° p2 *)
  if Array.length p1 <> Array.length p2 then failwith "erreur : produit permutations cardinal different" else
  Array.init 
  (Array.length p1)
  (fun i -> p1.(p2.(i)))

exception Non_bijective
let permutation_inverse p = 
    (* p-1*)
  let n = Array.length p in 
  let inverse_p = Array.make n (-1) in 
  for i = 0 to n-1 do 
    inverse_p.(p.(i)) <- i
  done;
  if Array.exists (fun x -> x = -1) inverse_p then begin
     raise Non_bijective end;  (* assure surjectivité ie que bijective*)
  inverse_p


let permutation_est_bijective p = 
  try 
    let _ = permutation_inverse p in true
  with
    |Non_bijective -> false


let permutation_neutre n = 
  (* identité de [|0, n-1|]*)
  Array.init n (fun i-> i) 


let permutation_uniforme n = 
  array_suffle (permutation_neutre n)


let tester_operations_permutations () = 

  prerr_string "debut test opérations permutations\n";
  let id8 = permutation_neutre 8 in 
  assert (permutation_neutre 5 = [|0;1;2;3;4|]);
  assert (permutation_neutre 0 = [||]);
  assert (permutation_inverse id8 = id8);
  assert (permutation_composition id8 id8 = id8);

  let miroir = [|7;6;5;4;3;2;1;0|] in 
  assert (permutation_inverse miroir = miroir);
  assert (permutation_composition miroir miroir = id8);

  assert (permutation_composition miroir id8 = miroir);
  assert (permutation_composition id8 miroir = miroir);

  let random = permutation_uniforme 8 in
  assert (permutation_composition random id8 = random);
  assert (permutation_composition id8 random = random);
  assert (permutation_composition (permutation_inverse random) random = id8);
  assert (permutation_composition random (permutation_inverse random) = id8);
  ()


let permutation_cycles p = 
  (* renvoie une liste de liste chacune representant un cycle, de longueur >= 2*)
  let n = Array.length p in 
  let cycles = ref [] in 
  let deja_vu = Array.make n false in
  let rec parcours_cycle debut_cycle i = 
    (* renvoie la suite du cycle de i @ debut_cycle*)
    let j = p.(i) in 
    if deja_vu.(i) then 
      debut_cycle
    else begin
        deja_vu.(i) <- true;
        parcours_cycle (i :: debut_cycle) j
    end
  in 
  for i = 0 to n-1 do
    if not deja_vu.(i) then 
      let cycle_i  =  parcours_cycle [] i in
        (* print_list cycle_i; *)
      if List.length cycle_i > 1 then begin
        cycles:= cycle_i :: !cycles
      end
  done;
  !cycles

let permutation_family p = 
  (* liste triée par ordre croissant des longueurs des cycles*)

  assert (Array.length p > 0);

  let list_cycles = permutation_cycles p in 
  let lengths_cycles = List.map (fun c -> List.length c) list_cycles in 
  let nb_fixed_points = Array.length p - List.fold_left (+) 0 lengths_cycles in
  let start_1 = List.init nb_fixed_points (fun i -> 1) in 
  List.sort compare (start_1 @ lengths_cycles)
  

let permutation_signature p =
  (* O(n) en temps et espace *)
  (* -1 ou 1*)
  (* l'algorithme naif est pas si pire pour n assez petit, comme 12*)
  (* beaucoup accélérement en temps constant les opérations du dessus*)

  let cycles = permutation_cycles p in 
  
  List.fold_left (fun mult cycle -> mult * (if (List.length cycle) mod 2 = 0 then -1 else 1)) 1 cycles


let permutation_uniforme_parite n parite =  
  let p = permutation_uniforme n in
  if parite * (permutation_signature p) = -1 then
    array_swap p 1 2;
  p


let permutation_order_cycles p = 

  let decomposition_p = permutation_cycles p in
  ppcm_famille (List.map List.length decomposition_p)


let permutation_order_quick p =
  (* let n = Array.length p in  *)
  (* let decomposition_p_factorial =  *)
  (* let decomposition_p_factorial = [] in  *)
  (* Exp.order_naif permutation_composition (permutation_neutre ) p  *)
  failwith "pas encore fait "


let tester_cycles () = 
  prerr_string "début test permutations cycles \n";
  for i = 2 to 100 do
    let neutral_i = permutation_neutre i in 
    assert (permutation_signature neutral_i = 1);
    assert (permutation_cycles neutral_i = []);
    assert (permutation_family neutral_i = List.init i (fun _ -> 1));

    let gros_cycle = Array.init i (fun j -> if j = i-1 then 0 else j + 1) in 

    if i>1 then begin
    assert ( List.length (permutation_cycles gros_cycle) = 1);
    assert (permutation_family gros_cycle = [i]);
    assert (permutation_family [|0|] = [1]);
    end;
    
    ()
  done;
  assert(permutation_signature [|1; 0|] = -1);
  assert(permutation_cycles [|2;1;0|] = [[2;0]]);
  assert (permutation_signature [|2;1;0|] = -1);  
  assert (permutation_signature [|1;2;0|] = 1);  

  assert (permutation_family [|1;0;3;4;2;5;7;6|] = [1;2;2;3]);
  ()

let action permutation vecteur = 

  (* si vecteur = (x1, ..., xn), renvoie (xp-1(1), ..., xp-1(n)) *)
  let inverse_p = permutation_inverse permutation in 
  let n = Array.length permutation in 
  if n <> Array.length vecteur then failwith "erreur : longueur permutation et vecteurs différentes" else
  Array.init n (fun i ->
    vecteur.(inverse_p.(i)))


let vecteur_addition v1 v2 diviseur = 
  (* v1 + v2 ou v1, v2 dans (Z/diviseurZ)^n*)
  Array.map2 (fun x y -> modulo (x + y) diviseur) v1 v2


let tester_vecteurs () =
  assert (action [|1;2;0|] [|0; 8; 67|] = [|67;0;8|]);
  assert (vecteur_addition [|1;1;1;1;1|] [|-1;0;1;2;3|] 3 = [|0;1;2;0;1|]);
  ()

let tester_permutations () =
  tester_operations_permutations ();
  tester_cycles ();
  tester_vecteurs (); 
  ()

let permutation_exp permutation k = Exp.exp_rapide permutation_composition (permutation_neutre (Array.length permutation)) permutation k

let permutation_order p = Exp.order_naif permutation_composition (permutation_neutre (Array.length p)) p 
