open Graph

(* assert false is of type ∀α.α, so the type-checker is happy. *)
(* clone_nodes récursif avec liste d'accumulateur/construction *)
let clone_nodes gr = n_fold gr new_node empty_graph

let gmap gr f = e_fold gr (fun b_graph arc -> new_arc b_graph {arc with lbl = f arc.lbl}) (clone_nodes gr)

let add_arc gr n1 n2 v =
  match find_arc gr n1 n2 with
  |Some arc -> new_arc gr {arc with lbl = arc.lbl + v}
  |None -> new_arc gr {src=n1 ; tgt= n2 ; lbl=v } 

let trouve_chemin gr source puit = 
  let rec dfs visite actuel =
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

(*let ford_fulkerson gr source puit =
  let grapheEcartInit  = createGraphEcart gr in 
  match (trouve_chemin (grapheEcartInit) source puit) with
  |[] 
*)
  (*
  edge(a, b).
  edge(b, c).
  edge(c, d).
  
  path(X, Y) :- edge(X, Z), path(Z,Y).
  *)