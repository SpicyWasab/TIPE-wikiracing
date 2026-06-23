open Str

(* définition des types *)
type page = {
  id: int;
  title: string;
  links: int list;
}

type graph = {
  n: int;
  pages: (int, page) Hashtbl.t;
}

(* idée : si la page est trop longue, on clique systématiquement sur le premier lien qui a un coefficient de jaccard suffisamment élevé *)
(* on va concevoir un algorithme simulant le comportement d'un joueur :
   - on dispose d'un historique (une pile), et le joueur n'est autorisé qu'à visiter les pages dans un ordre normal (en cliquant sur les pages), ou en dépilant l'historique (pas de "téléportation" vers une ancienne page);
   - à ne pas implémenter car pas le temps et potentiellement inutile : garder à l'esprit d'autres liens qui semblaient intéressants, dans la mesure où on pourrait retomber dessus et vouloir directement cliquer dessus si on se perd dans les méandres de wikipédia *)
type player = {
  instant_clic_threshold: float;
  page_too_long_threshold: int;
}

(* on va déjà chercher à parser notre fichier *)

(* parse une ligne du fichier "CSV" *)
let parse_line s =
  let lst = Str.split (Str.regexp ";;;") s in
  try
    let page_id, rest = (int_of_string (List.hd lst), List.hd (List.tl lst)) in 
    let last_comma_pos = String.rindex_from rest (String.length rest - 1) ',' in
    let page_title = Str.string_before rest last_comma_pos in
    try
      let page_links = List.map int_of_string (
        String.split_on_char
        ';'
        (
          List.hd (
            List.tl (
              String.split_on_char ' ' (
                Str.string_after rest last_comma_pos
              )
            )
          )
        )
      )
      in
      { id = page_id ; title = page_title ; links = page_links } 
    with | _ -> { id = page_id ; title = page_title ; links = [] }
  with |_ -> print_string s ; failwith "Erreur en parsant la ligne affichee.";;

assert (
  (parse_line "24;;;Algèbre de Boole (logique),16 465;3146200;7445;37501;94431;49364;17934;4230561;1493;13282332;10433;2332;2340;8016525;2858246;3500850")
  =
  { id = 24 ; title = "Algèbre de Boole (logique)" ; links = [ 465;3146200;7445;37501;94431;49364;17934;4230561;1493;13282332;10433;2332;2340;8016525;2858246;3500850 ]
  }
) ;;

(* parse_line "24;;;Algèbre de Boole (logique),16 465;3146200;7445;37501;94431;49364;17934;4230561;1493;13282332;10433;2332;2340;8016525;2858246;3500850" ;; *)

(* renvoie un graphe, qui est une table de hachage par id des pages *)
let parse_file filepath size =
  let pages = Hashtbl.create size in
  let instream = open_in filepath in
  try
    while true do
      let s = input_line instream in
      let s_page = parse_line s in
        Hashtbl.add pages s_page.id s_page
    done ;
  with |End_of_file -> close_in instream ;
  { pages ; n = size } ;;

print_string "Loading data..." ; print_newline ();;

let size = 14196 ;;
(* size déterminée par wordcount *)
let g = parse_file "GRAPHE2.CSV" size ;;

print_string "Data loaded !" ; print_newline () ;;

(* renvoie le poids, en terme de "temps de scroll" en secondes, entre deux sommets voisins, de u vers v *)
(* on considèrera qu'un utilisateur moyen lit consciemment en moyenne 1 lien par seconde, scroll inclus *)
let weight u v =
  let rec scroll links = match links with
    |[] -> 0.
    |p::q when p = v -> 1.
    |_::q -> 1. +. scroll q
  in scroll (Hashtbl.find g.pages u).links ;;

(* what is a Functor ?! *)
(* j'apprendrai ça l'an prochain en buvant de la liMonade j'imagine *)
(* id de page times flottant pour la priorité *)
module PQ = Pqueue.MakeMin (struct
  type t = int * float
  let compare a b = Float.compare (snd a) (snd b)
end)

let weighted_a_star graph s t h w =
  let q = PQ.create () in
  let dist = Hashtbl.create g.n in
  let traveled_dist = ref 0. in
  let anomalies = ref 0 in
  let pred = Hashtbl.create g.n in
  let i = ref 1 in
  PQ.add q (s, 0.) ;
  Hashtbl.replace dist s 0. ;
  try
    while not (PQ.is_empty q) do
      let (u, _) = Option.get (PQ.pop_min q) in
      if u = t then raise Exit
      else
        i := !i + 1 ; (* nouvelle page visitée *)
        List.iter (* on détermine sur quel lien cliquer ensuite *)
        (fun v ->
          if not (Hashtbl.mem dist v) || Hashtbl.find dist v > (Hashtbl.find dist u +. weight u v)
          then (
            Hashtbl.replace dist v (Hashtbl.find dist u +. weight u v) ;
            Hashtbl.replace pred v u ;
            PQ.add q (v, Hashtbl.find dist v +. w *. h v)
          )
        )
        (Hashtbl.find g.pages u).links ;
        if not (PQ.is_empty q) then (
          let (next, _) = PQ.get_min_elt q in
          (* on vérifie si c'est une "téléportation" *)
          if List.mem next (Hashtbl.find g.pages u).links then traveled_dist := !traveled_dist +. weight u next (* soit on clique sur le lien *)
          else anomalies := !anomalies + 1
        )
    done ;
    max_float, pred, i, traveled_dist, anomalies
  with |Exit -> (Hashtbl.find dist t, pred, i, traveled_dist, anomalies) ;;

(* distance de Jaccard, une première heuristique *)
(* l'idée est de s'intéreser à la distance de Jaccard entre
   la liste des sommets d'un sommet u et d'un sommet v *)
module IntSet = Set.Make(Int)

let jaccard u v =
  let set_u = IntSet.of_list (Hashtbl.find g.pages u).links in
  let set_v = IntSet.of_list (Hashtbl.find g.pages v).links in
  let numerator = float_of_int (IntSet.cardinal (IntSet.inter set_u set_v)) in
  let denominator = float_of_int (IntSet.cardinal (IntSet.union set_u set_v)) in
  (* print_float (1. -. numerator /. denominator) ; print_newline () ; *)
  1. -. numerator /. denominator ;;

let rec rebuild_path pred u v =
  let previous = Hashtbl.find pred v in (* print_string ((Hashtbl.find g.pages previous).title ^ "\n") ; *)
  if previous = u then v::[ u ]
  else v::(rebuild_path pred u previous) ;;

let rec print_path = function
  |[] -> ()
  |id::q -> (print_string ((Hashtbl.find g.pages id).title ^ "\n") ; print_path q) ;;

let total_time total_scroll_time visited_pages =
  total_scroll_time +. float_of_int visited_pages *. (0.75 +. 1.) ;; (* temps de chargement moyen d'une page : 0.75 secondes
                                                            temps pour appréhender la nouvelle page : 1 secondes*)

(* let (d, pred) = weighted_a_star g 8190 69471 (jaccard 69471) 5000. in
  let path = rebuild_path pred 8190 69471 in
  print_path path ; print_newline () ; print_float d ;; *)
let debug_play start goal w = let (d, pred, i, d_tot, ano) = weighted_a_star g start goal (jaccard goal) w in
  let path = rebuild_path pred start goal in
  print_string "Poids de l'heuristique : " ; print_float w ;
  print_newline () ; print_path path ;
  print_string "Distance optimale trouvée : " ; print_float d ;
  print_newline () ; print_string "Nombre de pages visitées : " ; print_int !i ;
  print_newline () ; print_string "Temps total : " ; print_float (total_time !d_tot !i) ;
  print_newline () ; print_string "Distance totale (temps de scroll uniquement) : " ; print_float !d_tot ;
  print_newline () ; print_string "Temps de scroll moyen par page : " ; print_float (!d_tot /. float_of_int !i) ;
  print_newline () ; print_string "Anomalies : " ; print_int !ano;;

(* debug_play 24 61 500. ;; *)
(* debug_play 8190 69471 500. ;; *) (* dernier essai réalisé concluant *)

(* let (d, pred) = weighted_a_star g 2332 125 (jaccard 125) 300. in
  let path = rebuild_path pred 2332 125 in
  print_path path ; print_newline () ; print_float d ;; *)

(* calcul de statistiques pour les graphes ensuite *)
(* on opère sur un échantillon de 20 parcours *)
let samples = [|
  (* départ, arrivée *)
  (24, 61) ;
  (61, 24) ;
  (8190, 69471) ;
  (69471, 8190) ;
  (14015, 238320) ;
  (238320, 14015) ;
  (387175, 316158) ;
  (316158, 387175)  ;
  (3169100, 7156709) ;
  (7156709, 3169100) ;
  (921340, 16071540) ;
  (11461327, 137411) ;
  (137411, 11461327) ;
  (16071540, 921340) ;
  (13898423, 11460899) ;
  (11460899, 13898423) ;
  (986994, 6863710) ;
  (6863710, 986994) ;
  (13435147, 2155786) ;
  (2155786, 13435147) ;
|] ;;

let weights = [| 0 ; 1 ; 5 ; 10 ; 25 ; 50 ; 100 ; 200 ; 500 ; 1500 ; 5000 |] ;; 
(* let weights = [| 0 |] ;; *)

(* l'idée c'est de faire un bête print au format CSV à rediriger vers un fichier *)
let process_average samples weights =
  let print_csv_line w i d_tot ano time_tot =
    print_float w ;
    print_string "," ;
    print_float i ;
    print_string "," ;
    print_float d_tot ;
    print_string "," ;
    print_float ano ;
    print_string "," ;
    print_float time_tot ;
    print_newline () in
  let n = Array.length samples in
  let nw = Array.length weights in
  print_string "poids,i,d_tot,ano,time_tot\n" ;
  for iw = 0 to nw - 1 do (* pour chaque poids *)
    let w = float_of_int weights.(iw) in
    let i_av = ref 0 in
    let d_tot_av = ref 0. in
    let ano_av = ref 0 in
    let time_tot_av = ref 0. in
    for i = 0 to n - 1 do
        let s, t = samples.(i) in
        let d, pred, i, d_tot, ano = weighted_a_star g s t (jaccard t) w in
        i_av := !i_av + !i ;
        d_tot_av := !d_tot_av +. !d_tot ;
        ano_av := !ano_av + !ano ;
        time_tot_av := !time_tot_av +. total_time !d_tot !i
    done ;
    print_csv_line w (float_of_int !i_av /. float_of_int n) (!d_tot_av /. float_of_int n) (float_of_int !ano_av /. float_of_int n) (!time_tot_av /. float_of_int n)
  done ;;

process_average samples weights ;;
