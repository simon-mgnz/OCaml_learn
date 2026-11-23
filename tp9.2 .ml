(* Parcours de graphes*)
(* Exercice 1*)

let parcoursProf g s = 
  let n = Array.length g in
  let tab = Array.make n true in
  let rec aux1 t acc = match t with 
    | u when tab.(u) -> tab.(u) <- false ;
        aux2 g.(t) (t::acc)
    | _ -> ()
  and aux2 li acc = match li with
    | [] -> ()
    | hd::tl -> aux1 hd acc; aux2 tl acc
  in aux1 s [];; 

let parcoursCycle g s = 
  let n = Array.length g in
  let tab = Array.make n false in
  let deuxieme_element li = match li with
    | _::hd2::_ -> hd2
    | _ -> -1
  in let rec coupe li i= match li with 
      | [] -> failwith "Nah, ça marche pas"
      | hd::tl when hd = i -> [i]
      | hd::tl -> hd :: coupe tl i
  in let rec aux1 t acc = match t with 
      | u when tab.(u) -> if  deuxieme_element acc = t then [] else t::coupe acc t
      | _ -> tab.(t)<-true ; aux2 g.(t) (t::acc)
  and aux2 li acc = match li with
    | [] -> []
    | hd::tl -> match aux1 hd acc with
      | [] -> aux2 tl acc
      | li -> li
  in aux1 s [];;


let rec cycle g = let n = Array.length g in 
  let visited = Arrat.make n false in
  let rec prochain_sommet i = match i with
    | j when j = n -> -1
    | j when visited.(j) -> prochain_sommet (i+1)
    | _ -> i
  in let rec aux i = let s = prochain_sommet i in match s with
    | -1 -> []
    | _ -> match parcoursCycle g s visited with
      | [] -> aux (i+1)
      | li -> li
        
(*4. O(n+p) *)

(* Exercice 2 *)
let plusCourtchemin g s1 s2 = 
  let parcours_largeur g i =
    let n = Array.length g (* nombre de sommets *)
    and a_traiter = Queue.create () (* file des sommets à traiter *)
    in let visited = Array.make n false (* tableau des sommets déjà \
+ visités *)
    in let rec aux1 q = match q with
        | q when Queue.is_empty q -> [] (* plus aucun sommet à traiter *)
        | _ -> let s = Queue.take q in
            aux2 q g.(s); (* on enfile tous les voisins *)
            s :: aux1 q
    and aux2 q li = match li with
      | [] -> ()
      | hd :: tl -> if not visited.(hd) then
            begin
              visited.(hd) <- true;
              Queue.push hd q;
            end;
          aux2 q tl
    in visited.(i) <- true;
    Queue.push i a_traiter; (* on enfile le sommet de départ *)
    aux1 a_traiter
  in parcours_largeur g s1;;
(* Pas terminé, c'est dur *)
