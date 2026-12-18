open Graph

(* assert false is of type ∀α.α, so the type-checker is happy. *)
(* clone_nodes récursif avec liste d'accumulateur/construction *)
let clone_nodes gr = n_fold gr new_node empty_graph

let gmap gr f = e_fold gr (fun b_graph arc -> new_arc b_graph {arc with lbl = f arc.lbl}) (clone_nodes gr)

let degre gr id = e_fold gr (fun acc arc -> if arc.src = id || arc.tgt = id then acc + 1 else acc) 0

let degre_max gr = n_fold gr (fun acc id -> max acc (degre gr id)) 0

let add_arc gr n1 n2 v =
  match find_arc gr n1 n2 with
  |Some arc -> new_arc gr {arc with lbl = arc.lbl + v}
  |None -> new_arc gr {src=n1 ; tgt= n2 ; lbl=v } 

let trouve_chemin gr source puit = 
  let rec dfs visite actuel = (*Fonction de recherche de chemin (utilise un parcours en profondeur)*)
    if actuel = puit then
      Some [actuel]
    else
      let arcs = out_arcs gr actuel in
      let rec explore_voisins liste_arcs =
        match liste_arcs with
        |[] -> None
        |arc::rest -> 
          if List.mem arc.tgt visite || arc.lbl = 0  then
            explore_voisins rest
          else
            match dfs (actuel::visite) arc.tgt with
            |Some path -> Some (actuel::path)
            |None -> explore_voisins rest
      in
      explore_voisins arcs
    in 
    dfs [] source;;

let update_graph gr chemin min_cap =
  let rec aux chemin gr =
    match chemin with
    |[] -> gr (* On a fini de parcourir tous les noeuds, le gr est à jour *)
    |[_] -> gr (* On a atteint le dernier sommet du chemin, le gr est à jour *)
    |n1::n2::rest ->
      let gr1 = add_arc gr n1 n2 (-min_cap) in  (*On enlève la capacité minimale de l'arc dans le graphe original*)
      let gr2 = add_arc gr1 n2 n1 min_cap in (*Ajoute un arc dans l'autre sens, ce qui correspond à l'arc de retour dans le graphe d'écart *)
    aux (n2::rest) gr2
  in aux chemin gr

let min_capacite gr chemin =
  let rec aux chemin min_cap =
    match chemin with
    |[] -> min_cap
    |[_] -> min_cap
    |n1::n2::rest -> 
      match find_arc gr n1 n2 with
      |Some arc -> aux (n2::rest) (min min_cap arc.lbl)
      |None -> failwith "Arc introuvable"
    in aux chemin max_int

let recup_arc_gr gr = e_fold gr (fun acc arc -> arc::acc) []

let createGraphEcart gr =
  let liste_arcs = (recup_arc_gr gr) in
  let rec aux liste acu gr = 
  match liste with
    |[] -> acu
    |{src=n1 ; tgt= n2 ; _ }::rest -> aux rest (add_arc acu n2 n1 0) gr 
  in aux liste_arcs gr gr
;;

let rec ford_fulkerson gr source puit =
  match trouve_chemin gr source puit with (*On cherche un chemin augmentant dans le graphe actuel *)
  | None -> (*Plus de chemin. L'algorithme est terminé*)
      gr
  | Some chemin -> (*Un chemin a été trouvé ! *)
      let min_cap = min_capacite gr chemin in (* On calcule le flot max qu'on peut faire passer *)
      let nouveau_graphe = update_graph gr chemin min_cap in (* On met à jour les capa du graphe (aller et retour) *)
      ford_fulkerson nouveau_graphe source puit (* On rappelle la fonc avec le nv graphe pour trouver le chemin suivant *)
  
(*
  edge(a, b).
  edge(b, c).
  edge(c, d).
  
  path(X, Y) :- edge(X, Z), path(Z,Y).
*)