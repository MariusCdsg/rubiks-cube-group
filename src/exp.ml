

let rec exp_rapide operation neutre x n = 
  (* operation (operation ()... [nfois] ) [x]*)
  match n with
    | 0 -> neutre
    | 1 -> x
    | _ -> if (n mod 2) = 0 then
      let calcul_racine = (exp_rapide operation neutre x (n/2)) in 
      operation calcul_racine calcul_racine

    else if n mod 2 = 1 then
      operation
        x
       (exp_rapide operation neutre x (n-1))
    else failwith "erreur exp rapide cas impossible, ou n negatif "

let rec factoriel n = if n < 0 then failwith "factoriel negatif impossible" else if n = 0 || n = 1 then 1 else n * factoriel (n-1)


exception Trouve of int 
let order_naif operation neutre x = 
  
  let xn = ref x in 
  let i = ref 1 in 


  try 
    while true do 
      if !xn = neutre then begin
        raise (Trouve !i)
      end;
      xn := operation !xn x;
      incr i;
    done; -1
  with |Trouve k -> k
