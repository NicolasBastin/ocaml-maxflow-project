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
  let graph = from_file infile in

  (match Tools.trouve_chemin (Tools.gmap graph int_of_string) _source _sink with
    |None -> Printf.printf "Echec, pas de chemin trouvé"
    |Some path -> Printf.printf "Succès, chemin trouvé :";
    List.iter (fun n -> Printf.printf "%d -> " n) path;
    Printf.printf "Fin \n";
    let test_min_capa = Tools.min_capacite (Tools.gmap graph int_of_string) path in
    Printf.printf "La plus petite capacite sur ce chemin est de %d \n" test_min_capa;
    let test_update_graph = Tools.update_graph (Tools.gmap graph int_of_string) path test_min_capa in
    Printf.printf "Le graphe mis à jour est : \n";
  );



  let graph1 = Tools.gmap (Tools.createGraphEcart (Tools.gmap graph int_of_string)) string_of_int in 
  
  
  (* Export the graph to dot format (Graphviz) *)
  let () = export outfile graph1 in
  ()