
open Utils
open Permutations



type cuben_even = {
  size : int;
  cornerp: int array;
  cornero : int array;
  wingsp : int array array;
  zcp : int array array;
  zep : int array array array;
}

type cuben_odd = {
  size : int;
  even_part : cuben_even;
  midgep : int array;
  midgeo : int array;
  zplusp : int array array;
}

type cuben =
  |Even of cuben_even
  |Odd of cuben_odd


let cuben_identity n =
  let even_identity n = 
  let cercles = (n-2)/2 in 

  {
    size = n;
    cornerp = permutation_neutre 8; 
    cornero = Array.make 8 0; 
    wingsp = Array.init cercles (fun _ -> permutation_neutre 24);
    zcp = Array.init cercles (fun _ -> permutation_neutre 24);
    zep = Array.init cercles (
      fun i -> Array.init cercles (
        fun j -> 
          if i = j then [||] else
          permutation_neutre 24 
      )
    );
  }
  in
  assert (n>1);
  if n mod 2 = 0 then
    Even (even_identity n)
  else 
    Odd {
    size = n;
    even_part = 
    (let id_minus = even_identity (n-1) in 
    id_minus);
    midgep = permutation_neutre 12;
    midgeo = Array.make 12 0; 
    zplusp = Array.init ((n-3)/2) (fun _ -> permutation_neutre 24);
    }


let print_cuben c' = 

  let print_even c = 
    Printf.eprintf "permutation des coins : "; print_array c.cornerp;
    Printf.eprintf "orientation des coins : "; print_array c.cornero;
    Printf.eprintf "permutation des wings : "; print_2array c.wingsp;
    Printf.eprintf "permutation des centers x : "; print_2array c.zcp;
    Printf.eprintf "permutation des centers edges (pas +) : \n"; print_3array c.zep;
    ()
  in 
  match c' with
    |Even ce -> 
      Printf.eprintf "Cube de taille %d : \n" ce.size;
      print_even ce
    |Odd co -> 
      Printf.eprintf "Cube de taille %d : \n" co.size;
      print_even co.even_part;
      Printf.eprintf "permutation des centres plus : "; print_2array co.zplusp;
      Printf.eprintf "permutation des midges : "; print_array co.midgep;
      Printf.eprintf "orientation des midges : "; print_array co.midgeo;
      


exception Trouve_mauvais
let cuben_is_reachable (cube:cuben) : bool = 
  
  let cuben_even_is_reachable cube = 

  
  let signature_coins = permutation_signature cube.cornerp in 
  let cercles = (cube.size-2) / 2 in 


  let signatures_wings = Array.init cercles (fun i -> 
    (* print_array cube.wingsp.(i); *)
    
    permutation_signature cube.wingsp.(i)) in 
  (* print_array signatures_wings; *)

  modulo (Array.fold_left (+) 0 cube.cornero) 3 = 0 &&
  (* yi = 0 déjà fait car implémentation *)
  
  try 
    for i = 0 to cercles - 1 do
      (* Printf.eprintf " i = %d\n" i; *)
      if signature_coins <> permutation_signature cube.zcp.(i) then 
        raise Trouve_mauvais;
      for j = 0 to cercles - 1 do 
        if i <> j then 
        let signature_ze_ij = permutation_signature cube.zep.(i).(j) in 
        (* Printf.eprintf " j = %d, signature zeij = %d \n" i signature_ze_ij; *)
        if signature_ze_ij <>
           signature_coins * signatures_wings.(i) * signatures_wings.(j) then begin
          raise Trouve_mauvais end

      done

    done;
    true
  with
    |Trouve_mauvais -> false

  in
  match cube with
    |Even ce -> cuben_even_is_reachable ce
    |Odd co -> 
      cuben_even_is_reachable co.even_part
      && modulo (Array.fold_left (+) 0 co.midgeo) 2 = 0
      && permutation_signature co.midgep =
         permutation_signature co.even_part.cornerp
      && 
      try for i = 0 to (co.size-3)/2 -1 do
        if not (
            permutation_signature co.zplusp.(i) = 
            permutation_signature co.even_part.cornerp * 
            permutation_signature co.midgep *
            permutation_signature co.even_part.wingsp.(i)
        )
        then raise Trouve_mauvais
        done; true
      with |Trouve_mauvais -> false
      



let cuben_uniforme_non_valide n = 
  
  let cuben_even_uniforme_non_valide n = 
  let cercles = (n-2)/2 in 
  {
    size = n;
    cornerp = permutation_uniforme 8; 
    cornero = array_uniforme 3 8; 
    wingsp = Array.init cercles (fun _ -> permutation_uniforme 24);
    zcp = Array.init cercles (fun _ -> permutation_uniforme 24);
    zep = Array.init cercles (
      fun i -> Array.init cercles (
        fun j-> 
          if i = j then [||] else
          permutation_uniforme 24 
      )
    );
  }
  in 
  if modulo n 2 = 0 then 
    Even (cuben_even_uniforme_non_valide n)
  else
    Odd {
      size = n;
      even_part = cuben_even_uniforme_non_valide (n-1);
      midgep = permutation_uniforme 12; 
      midgeo = array_uniforme 2 12; 
      zplusp = Array.init ((n-3)/2) (fun _ -> permutation_uniforme 24);
    }


exception Trouve_cuben of cuben
let cuben_uniforme_valide size = 
  try 
    while true do
      let essai = cuben_uniforme_non_valide size in 
      if cuben_is_reachable essai then raise (Trouve_cuben essai)
    done;
    failwith "impossible";
  with
    |Trouve_cuben c -> c

let cuben_quick_valide n = 
  let even_quick_valide size = 
  let cornerp = permutation_uniforme 8 in 
  let parite_coins = permutation_signature cornerp in 
  let cornero = array_uniforme_oriente 3 8 in 
  let cercles = (size - 2)/2 in
  let zcp = Array.init
    cercles
    (fun i -> permutation_uniforme_parite 24 parite_coins)in
  let wingsp_parite = Array.make cercles 67 in
  let wingsp = Array.init
    cercles
    (fun i -> let wi = permutation_uniforme 24 in 
    wingsp_parite.(i) <- permutation_signature wi;
    wi
    )in
  let zep = Array.init 
    cercles
    (fun i ->  
      Array.init cercles (
      fun j -> 
        if i = j then [||] else
        permutation_uniforme_parite 24 
        (parite_coins * wingsp_parite.(i) * wingsp_parite.(j)) 
      )
    )
  in
  {
    size;
    cornerp;
    cornero;
    wingsp;
    zcp;
    zep;
  }
  in 
  if modulo n 2 = 0 then
    Even (even_quick_valide n)
  else
    let even_part = even_quick_valide (n-1) in
    let parite_coins = permutation_signature even_part.cornerp in
    let midgep = permutation_uniforme_parite 12 parite_coins in 
    let parite_midge = permutation_signature midgep in 
    let zplusp = Array.init ((n-3)/2) (fun i ->
          let parite_zpi = parite_coins * 
          parite_midge * (permutation_signature even_part.wingsp.(i)) in
          permutation_uniforme_parite 24 parite_zpi) in
    Odd {
      size = n;
      even_part = even_part;
      midgep = midgep;
      midgeo = array_uniforme_oriente 2 12;
      zplusp = zplusp;
    }


let cuben_produit c1 c2 = 
  
  let produit_tableaux tab1 tab2 = 
    Array.map2 (fun p1 p2 -> permutation_composition p2 p1) tab1 tab2
  in
  let even_produit (c1:cuben_even) (c2:cuben_even) = 
  assert (c1.size = c2.size);
  {
    size = c1.size;
    cornerp = permutation_composition c2.cornerp c1.cornerp;
    cornero = vecteur_addition c1.cornero (action c1.cornerp c2.cornero) 3;
    wingsp = produit_tableaux c1.wingsp c2.wingsp;
    zcp = produit_tableaux c1.zcp c2.zcp;
    zep = Array.map2 (fun tab1 tab2 -> 
    
    (* assert ((tab1 = [||]) = (tab2 = [||])); *)
    assert (Array.length tab1 >= 1);
    assert (Array.length tab2 >= 1);
    produit_tableaux tab1 tab2) c1.zep c2.zep;
  }
  in
  match c1, c2 with
    |Even ce1, Even ce2 -> Even (even_produit ce1 ce2)
    |Odd co1, Odd co2 ->
    let ev =  even_produit co1.even_part co2.even_part in 
      Odd {
        size = co1.size; 
        even_part = ev;
        midgep = permutation_composition co2.midgep co1.midgep;
        midgeo = vecteur_addition co1.midgeo (action co1.midgep co2.midgeo) 2;
        zplusp = produit_tableaux co1.zplusp co2.zplusp;
      }
    |_ -> failwith "produit impossible, taille de cube de parite differente"


let cuben_order (c:cuben) = 
  let n = (match c with
    |Even ce -> ce.size
    |Odd co -> co.size)
  in
  Exp.order_naif cuben_produit (cuben_identity n) c

let cuben_quick_order cube = 
  let map_order tab = List.init (Array.length tab) 
  (fun i-> permutation_order_cycles tab.(i)) in
  let even_quick_order (c:cuben_even) = 
    let cercles = (c.size - 2) / 2 in
    let corner_order = 
      Cube3.(
      let cube_coins = 
        {
          cp = c.cornerp;
          co = c.cornero;
          ep = permutation_neutre 12;
          eo = Array.make 12 0;
      } in
      cube_order cube_coins
      )
    in 
    let wings_orders = map_order c.wingsp in
    let zcp_orders = map_order c.zcp in
    let zep_orders = List.flatten (List.init cercles (fun j-> map_order c.zep.(j)
    )) in
    let touts_les_orders = List.flatten 
    [wings_orders; zcp_orders; zep_orders; [corner_order]] in 
    ppcm_famille touts_les_orders
  in
  match cube with
    |Even ce -> even_quick_order ce
    |Odd c_odd ->
      let even_order = even_quick_order c_odd.even_part in 
      let midge_order = 
        Cube3.(
        let cube_midge = {
          cp = permutation_neutre 8;
          co = Array.make 8 0;
          ep = c_odd.midgep;
          eo = c_odd.midgeo;
        } in
        cube_order cube_midge
        )
      in 
      let zplus_orders = map_order c_odd.zplusp in 
      ppcm_famille (even_order :: midge_order :: zplus_orders)

let tester_cuben () = 

  prerr_string "début des tests cube n.\n ";
  

  for i = 2 to 20 do 
    (* assert (cuben_is_reachable (cuben_identity 5)); *)
    let id_i = (cuben_identity i) in
    assert (cuben_is_reachable id_i);
    assert (cuben_quick_order id_i = 1);

  done;
  
  for i = 2 to 30 do
    (* let ca = cuben_uniforme_valide (2*i) in  *)
    let ca = cuben_quick_valide i in 
    (* let cb = cuben_uniforme_valide (2*i) in  *)
    let cb = cuben_quick_valide i in 

    let id_i = (cuben_identity i) in
    assert (cuben_is_reachable id_i);
    assert (cuben_quick_order id_i = 1);

    assert (cuben_produit ca id_i = ca);
    assert (cuben_produit id_i ca = ca);

    assert (cuben_is_reachable ca);
    assert (cuben_is_reachable cb);
    assert (cuben_is_reachable (cuben_produit ca cb));
    ()

  done;
  for i=2 to 4 do
    let c_rdm = cuben_quick_valide i in
    let order_naif = cuben_order c_rdm in
    let order_quick = cuben_quick_order c_rdm in
    assert (order_naif = order_quick);
  done;
  ()

let tester_order_cuben () = 

  let tab_orders = Hashtbl.create 100 in 
  
  print_cuben (cuben_uniforme_valide 7);
  
  for i = 2 to 1000 do
    (* assert (cuben_order (cuben_identity i) = 1); *)
    let cuben_rdm = cuben_uniforme_valide 5 in 
    let order_c = cuben_order cuben_rdm in 
    (match Hashtbl.find_opt tab_orders order_c with
      |None -> Hashtbl.add tab_orders order_c 0
      |Some nb_order -> Hashtbl.replace tab_orders order_c (nb_order +1)
    );

    Printf.eprintf "i %d, order %d%!\n" i order_c;
  done;
  Hashtbl.iter (fun order nb_order -> Printf.eprintf " il y a %d element d'order order %d\n" nb_order order) tab_orders;
  ()
  
