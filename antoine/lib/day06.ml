let list_from_file file = In_channel.with_open_text file In_channel.input_lines

let safe_find graph key =
  match Hashtbl.find_opt graph key with None -> [] | Some x -> x

let extract_nodes line =
  let separate_comma l = String.split_on_char ',' l in

  let before_dash t =
    match String.split_on_char '-' t with
    | first :: q -> (first, separate_comma (List.hd q))
    | [] -> failwith "Invalid input"
  in
  before_dash line

let construct_graph file =
  let list = list_from_file file in
  let graph = Hashtbl.create 10 in

  let rec aux l =
    match l with
    | t :: q ->
        (*first element is the node we look at and the second is '-'*)
        let key, values = extract_nodes t in
        List.iter
          (fun value ->
            (*both direction*)
            Hashtbl.replace graph key (value :: safe_find graph key);
            Hashtbl.replace graph value (key :: safe_find graph value))
          values;
        aux q
    | [] -> ()
  in
  aux list;
  graph

let rec print_char_list l =
  match l with
  | t :: q ->
      Format.printf "%c " t;
      print_char_list q
  | [] -> Format.printf "END\n"

let show_graph graph =
  Hashtbl.iter
    (fun key value ->
      Format.printf "%c - " key;
      print_char_list value)
    graph

module StringSet = Set.Make (String)

let bfs_step graph to_explore visited =
  let rec aux l visit acc =
    match l with
    | t :: q when not (StringSet.mem t visit) ->
        aux q (StringSet.add t visit) (safe_find graph t @ acc)
    | _ :: q -> aux q visit acc
    | [] -> (acc, visit)
  in
  aux to_explore visited []

let compare_set set1 set2 set3 set4 =
  let inter_set1 = StringSet.inter set1 set2 in
  let inter_set2 = StringSet.inter set3 set4 in
  let all_inter = StringSet.inter inter_set1 inter_set2 in
  if StringSet.cardinal all_inter = 1 then
    List.hd (StringSet.elements all_inter)
  else ""

let show_list l =
  List.iter (fun c -> Format.printf "%s" c) l;
  Format.printf "\n"

let get_corner graph =
  let result =
    Hashtbl.fold
      (fun key value acc -> if List.length value = 2 then key :: acc else acc)
      graph []
  in
  match result with
  | a :: b :: c :: d :: _ -> (a, b, c, d)
  | _ -> failwith "Not enough corners"

let four_src_convergent_bfs file =
  let graph = construct_graph file in
  let s1, s2, s3, s4 = get_corner graph in

  let rec loop (e1, v1) (e2, v2) (e3, v3) (e4, v4) =
    let result = compare_set v1 v2 v3 v4 in
    if result <> "" then result
    else
      loop (bfs_step graph e1 v1) (bfs_step graph e2 v2) (bfs_step graph e3 v3)
        (bfs_step graph e4 v4)
  in
  let init = StringSet.empty in
  loop ([ s1 ], init) ([ s2 ], init) ([ s3 ], init) ([ s4 ], init)

(*Part 2*)
(*Idée : trouver la distance de l'ID id avec les 3 ids (1,2,3) dans le graphe
         en utilisant les coordonées de 1,2,3 : on prends le point d'intersection
         des 3 cercles de centre 1,2,3 et de rayon la distance entre id et 1,2,3
*)

let bfs graph start target =
  let rec loop (to_explore, visited) distance =
    if StringSet.mem target visited then distance - 1
    else loop (bfs_step graph to_explore visited) (distance + 1)
  in
  loop ([ start ], StringSet.empty) 0

let transforms =
  [
    (fun (r, c) -> (r, c));
    (fun (r, c) -> (r, -c));
    (fun (r, c) -> (-r, c));
    (fun (r, c) -> (-r, -c));
    (fun (r, c) -> (c, r));
    (fun (r, c) -> (c, -r));
    (fun (r, c) -> (-c, r));
    (fun (r, c) -> (-c, -r));
  ]

let sub (a1, b1) (a2, b2) = (a1 - a2, b1 - b2)

(* 2. Trouve un coin adjacent à s1 (celui à distance minimale L = N - 1) *)
let find_adjacent_corner graph s1 others =
  List.fold_left
    (fun (best_c, best_d) c ->
      let d = bfs graph s1 c in
      if d < best_d then (c, d) else (best_c, best_d))
    ("", max_int) others

(* 3. Calcule les coordonnées finales de target_id *)
let pos file target_id (id1, x1, y1) (id2, x2, y2) (id3, x3, y3) =
  let graph = construct_graph file in
  let s1, s2, s3, s4 = get_corner graph in
  let c1 = s1 in
  let c2, l = find_adjacent_corner graph c1 [ s2; s3; s4 ] in

  (* Coordonnées locales uniques (r, c) depuis les deux coins adjacents *)
  let local_pos id =
    let d1 = bfs graph c1 id in
    let d2 = bfs graph c2 id in
    ((d1 - d2 + l) / 2, (d1 + d2 - l) / 2)
  in

  let p1 = local_pos id1 in
  let p2 = local_pos id2 in
  let p3 = local_pos id3 in
  let pt = local_pos target_id in

  (* Trouve l'orientation qui aligne les vecteurs 1->2 et 1->3 *)
  let v12_local = sub p2 p1 in
  let v13_local = sub p3 p1 in
  let v12_real = (x2 - x1, y2 - y1) in
  let v13_real = (x3 - x1, y3 - y1) in

  let transform =
    List.find
      (fun t -> t v12_local = v12_real && t v13_local = v13_real)
      transforms
  in

  (* Applique cette orientation + la translation de id1 à target_id *)
  let dx, dy = transform (sub pt p1) in
  (x1 + dx, y1 + dy)
