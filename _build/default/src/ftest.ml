open Gfile
  
let () =

  (* Check the number of command-line arguments *)
  if Array.length Sys.argv <> 5 then
    begin
      Printf.printf
        "\n ✻  Usage: %s infile source sink outfile\n\n%s%!" Sys.argv.(0)
        ("      infile  : input file containing a graph\n" ^
         "      source  : identifier of the source vertex (used by the ford-fulkerson algorithm)\n" ^
         "      sink    : identifier of the sink vertex (ditto)\n" ^
         "      outfile : output file in which the result should be written.\n\n") ;
      exit 0
    end ;


  (* Arguments are : infile(1) source-id(2) sink-id(3) outfile(4) *)
  
  let infile = Sys.argv.(1)
  and outfile = Sys.argv.(4)
  
  (* These command-line arguments are not used for the moment. *)
  and _source = int_of_string Sys.argv.(2)
  and _sink = int_of_string Sys.argv.(3)
  in

  (* Open file *)
  (*Lecture et conv en int graph *)
  let is_biparti = Biparti.check_file_is_bipartite infile in
  Printf.printf "%B" is_biparti;
  let (node_gauche,node_droit) = Biparti.partition infile in
  let () = List.iter (Printf.printf "%d") node_gauche;
  Printf.printf "\n";
  let () = List.iter (Printf.printf "%d") node_droit;
  let graph = from_file infile in
  (*let int_graph = Tools.gmap graph int_of_string in
  Printf.printf "\n=== Test de l'algo de Ford-Fulkerson ===\n";*)

  (*Recherche du chemin *)
  (*
  begin match Tools.trouve_chemin int_graph _source _sink with
  | None -> 
      Printf.printf "-> Aucun chemin trouvé.\n\n";
      export outfile graph (* On exporte le graphe d'origine *)

  | Some path -> 
      Printf.printf "-> Chemin trouvé.\n";
      let min_cap = Tools.min_capacite int_graph path in
      Printf.printf "-> Flot à faire passer : %d\n" min_cap;

      (* mise à jour du gr *)
       ANCIEN TEST : update_graph int_graph path min_cap 
      let new_int_graph = Tools.update_graph int_graph path min_cap in
      Printf.printf "-> Graphe mis à jour !\n\n";

      let final_string_graph = Tools.gmap new_int_graph string_of_int in *)

  (*let graphe_final = Tools.ford_fulkerson int_graph _source _sink in
  let final_string_graph = Tools.gmap graphe_final string_of_int in*)
  export outfile graph;