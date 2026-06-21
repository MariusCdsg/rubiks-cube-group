
let _ = Random.self_init ()

let print_array a = 
  Array.iter (fun x-> Printf.eprintf "%d; " x) a; prerr_newline ()
let print_list a = 
  List.iter (fun x-> Printf.eprintf "%d; " x) a; prerr_newline ()

let print_list_list ll =
  List.iter (fun l -> Printf.eprintf "\n][\n"; print_list l) ll;
  prerr_newline()
let print_2array aa =
  Array.iter (fun a -> Printf.eprintf "\n][\n"; print_array a) aa;
  prerr_newline()
let print_3array aaa = 
  for i = 0 to -1 + Array.length aaa do
    for j = 0 to -1 + Array.length aaa.(0) do
      Printf.eprintf "i=%d, j=%d:" i j;
      print_array aaa.(i).(j)
    done;
  done
let print_bool b =
  if b then prerr_string "true\n"
  else  prerr_string "false\n"

let of_array a = 
  List.init (Array.length a) (fun i-> a.(i))


let modulo k n = 
  (* reste dans la division euclidienne de k par n*)
  ((k mod n) + n) mod n 

let delta a b =
  if a = b then 1 else 0

let array_uniforme max_exclude length =
  Array.init length (fun _-> Random.int max_exclude)

let array_uniforme_oriente max_exclude length =
  assert (length >= 1);
  let non_oriente = array_uniforme max_exclude length in 
  let orientation = Array.fold_left (+) 0 non_oriente in
  non_oriente.(0) <- modulo (non_oriente.(0) - orientation) max_exclude;
  non_oriente

let array_swap a i j = let tmp = a.(i) in a.(i)<-a.(j); a.(j)<-tmp

let array_suffle a = 
  let n = Array.length a in 
  for j=n-1 downto 1 do
    let i_random = Random.int (1+j) in (* 0 inclu, j+1 exclu, car on peut juste swap j j*)
    array_swap a i_random j;
  done;
  a

let randint_range min_int max_int = 
  (* inclusif et exclusif *)
  Random.int (max_int - min_int) + min_int

let iterations_fonction f entrees = 
  match entrees with
    |[] -> failwith "impossible d'executer f dans le vide."
    |x1 :: reste -> List.fold_left f x1 reste 

let rec pgcd a b = 
  if b = 0 then a else
  let r = modulo a b in 
  pgcd b r

let ppcm a b = 
  if a = 0 || b = 0 then
    0
  else
    a / (pgcd a b) * b

let ppcm_famille l = 
  if List.length l = 0 then 1 else
  iterations_fonction ppcm l

let tester_pgcd () =
  assert (pgcd 5 15 = 5);
  for i = 0 to 100 do
    assert (pgcd i 0 = i);
    assert (pgcd 1 i = 1);
    assert (ppcm i 0 = 0);
    assert (ppcm 1 i = i);
    assert (pgcd i i = i);
    assert (ppcm i i = i);

  done;
  for i = 0 to 10 do
    for j = 0 to 10 do
      assert(pgcd i j = pgcd j i);
      assert(ppcm i j = ppcm j i);
    done

  done;
  assert (ppcm_famille [2;3;5] = 30);
  assert (ppcm_famille [4; 9; 6] = 36);

  ()


let tester_iterations () = 
  let addition x y = x + y in 
  assert (iterations_fonction addition [1] = 1);
  assert (iterations_fonction addition [1;2;3;4] = 10);
  assert (iterations_fonction addition [-1;2;3;-4;67] = 67);

  ()
  


let tester_modulo () = 
  assert (modulo (-7) 11 = 4);
  assert (modulo (-3) 4 = 1);
  assert (modulo (-7) 4 = 1);
  assert (modulo (67) 6 = 1);
  ()


let tester_utils () = 
  tester_pgcd ();
  tester_modulo ();
  tester_iterations ();
  ()

  (* pas de test aléatoire ... *)