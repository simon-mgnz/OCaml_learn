let prim g s0 =
  let n = Array.length g in 
  let w = Array.make n false in 
  let g' = Array.make n [] in
  let ajout_arete i j p = begin
    g'.(i) <- (j,p)::g'.(i);
    g'.(j) <- (i,p)::g'.(j);
  end 
  in let rec arete_min i li pmin arete_mini= match i,li with
      | j,_ when j = n -> fst arete_mini, snd arete_mini, pmin (*on renvoie*)
      | _,[] -> arete_min (i+1) g.(i+1) pmin arete_mini (*On a épuisé les voisins, sommet suivant*)
      | j, (k,p)::tl when p<pmin && w.(j) <> w.(k) -> arete_min i tl p (j,k) (*On cherche la queue de la liste*) 
      | j, (k,p)::tl -> arete_min i tl pmin arete_mini (*Autres cas*)
  in w.(0) <- true;
  for _ = 1 to n do
    let i,j,p = arete_min 0 g.(0) infinity (-1,-1) in ajout_arete i j p;
    w.(i) <- true;
    w.(j) <- true;
  done;
  g';;
    
    
