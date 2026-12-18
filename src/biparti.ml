let check_file_is_bipartite path =
  let infile = open_in path in
  
  (* On fait une boucle qui accumule les noeuds de gauche et de droite *)
  let rec loop gauche droite =
    try
      let line = String.trim (input_line infile) in
      
      if line = "" then loop gauche droite
      else match line.[0] with
      | 'e' ->
          (* On extrait src et tgt en ignorant la fin de la ligne *)
          Scanf.sscanf line "e %d %d %s" (fun src tgt _ ->
            (* src ne doit pas être à droite, et tgt ne doit pas être à gauche *)
            if List.mem src droite || List.mem tgt gauche then 
              false (* On arrête tout et on renvoie false car ce n'est pas un graphe biparti *)
            else 

              loop (src :: gauche) (tgt :: droite)
          )
      | _ -> loop gauche droite (* on ignore les commentaires et les 'n' *)
      
    with 
    | End_of_file -> 
        close_in infile; 
        true (* On a lu tout le fichier sans erreur *)
    | e -> 
        close_in_noerr infile; 
        Printf.printf "Erreur de lecture : %s\n" (Printexc.to_string e);
        false
  in
  
  loop [] [];;
  
let partition path = 
  let infile = open_in path in
  (* On fait une boucle qui accumule les noeuds de gauche et de droite *)
  let rec loop (node_left,node_right) =
    try
      let line = String.trim (input_line infile) in
      
      if line = "" then loop (node_left,node_right)
      else match line.[0] with
      | 'e' ->
          (* On extrait src et tgt en ignorant la fin de la ligne *)
          Scanf.sscanf line "e %d %d %s" (fun src tgt _ ->
            (* src est ajouté dans la liste des noeuds gauche, et tgt est ajouté dans la liste des noeuds droit*)
            loop (src::node_left, tgt::node_right)
          )
      | _ -> loop (node_left,node_right)(* on ignore les commentaires et les 'n' *)
      
    with 
    | End_of_file -> 
        close_in infile; 
        (node_left,node_right) (* On a lu tout le fichier sans erreur et on renvoie les 2 listes*)
  in
  
  loop ([],[]);;


let build_H gr node_left =
  let delta = degre_max gr in
  let offset = (n_fold gr (fun acc id -> max acc id) 0) + 1 in
  let cp = n_fold gr (fun acc id -> new_node acc id ) empty_graph in
  let cp = n_fold gr (fun acc id -> new_node acc (id+offset)) cp in
  let h_arcs =
    e_fold gr (fun acc arc ->
      let acc1 = new_arc acc { src = arc.src; tgt = arc.tgt; lbl = 1 } in
      new_arc acc1 { src = arc.tgt + offset; tgt = arc.src + offset; lbl = 1 }
    ) cp
  in
  let h_final = n_fold gr (fun acc v ->
      let k = delta - degre gr v in
      if k > 0 then
        if List.mem v node_left then
          new_arc acc { src = v; tgt = v + offset; lbl = k }
        else
          new_arc acc { src = v + offset; tgt = v; lbl = k }
      else
        acc
    ) h_arcs
  in
  (h_final, offset)