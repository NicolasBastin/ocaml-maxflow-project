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
