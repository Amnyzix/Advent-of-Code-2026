(*
1) Grid is always a square
2) Grid is not unique (vertical and horizontal symmetry are valid)
3) Connection rules :
    - 2 connection point is a corner
    - 3 connection point is a frontier
    - 4 connection point is a midfielder
*)
let parseLine line =
  let groups = String.split_on_char ',' line in
  match groups with 
   | a::q -> let otherDests = List.map (fun s -> int_of_string s) q in
             let sepIdx =  String.index a '-' in
             let origin = int_of_string (String.sub a 0 sepIdx) in
             let firstDest = int_of_string (String.sub a (sepIdx+1) (String.length a - sepIdx - 1)) in
              origin, (firstDest::otherDests)
   | _ -> failwith "Pattern error"

let readDataToArray filename =
  let input = open_in filename in
    let rec parse accList =
    try
      let l = parseLine (input_line input) in
      parse (l::accList)
    with
    | End_of_file -> accList
  in let data = parse [] in
  let n = List.fold_left 
    (fun m v -> let ori, dest = v in
                  let temp = max m ori in
                  max temp (List.fold_left (fun innerM innerV -> max innerM innerV) 0 dest))
                  0 data in
  let arr = Array.make n [] in
  List.iter (fun v -> let ori, dest = v in arr.(ori-1)<-dest) data;
  close_in input;
  arr

let toNotOriented arr =
  Array.iteri (fun i iConn -> 
                List.iter (fun jId -> 
                            let iId = i+1 in
                            let j = jId - 1 in
                            let jConn = arr.(j) in
                            if iId <> jId && not (List.mem iId jConn) then
                                arr.(j)<-(iId::jConn)) iConn) arr;
  arr

(* Being middle is having 4 connections and a the same Manhattan distance to every 4 corners *)
let computeManhattanDistance cornerId arr =
  let res = Array.make (Array.length arr) 0 in
  let visited = Array.make (Array.length arr) false in
  let queue = Queue.create () in
  visited.(cornerId - 1) <- true;
  Queue.add (cornerId, 0) queue;
  while not (Queue.is_empty queue) do
    let currentId, d = Queue.take queue in
    res.(currentId - 1) <- d;
    List.iter (fun conn ->
        if not visited.(conn - 1) then begin
          visited.(conn - 1) <- true;
          Queue.add (conn, d + 1) queue
        end) arr.(currentId - 1)
  done;
  res

module IntSet = Set.Make(Int)
let nodesAtDistance target dists =
  let _, set =
    Array.fold_left
      (fun (i, acc) d -> (i + 1, if d = target then IntSet.add i acc else acc))
      (1, IntSet.empty) dists
  in
  set
let findCorners arr =
  let _, corners = Array.fold_left
    (fun (idx, acc) l ->
       (idx + 1, if List.length l = 2 then (idx + 1) :: acc else acc))
    (0, []) arr
  in corners
let findMid arr =
  let nodeCount =
    Array.fold_left (fun acc l -> if l <> [] then acc + 1 else acc) 0 arr in
  (* nodeCount is necessary because some ids are skipped in data 
     To be more specific, id 2026 pops in the list that goes up to 1681*)
  let k = int_of_float (Float.round (sqrt (float_of_int nodeCount))) in
  let target = k - 1 in
  let cornerIds = findCorners arr in
  let candidateSets =
    List.map (fun c -> nodesAtDistance target (computeManhattanDistance c arr)) cornerIds
  in
  match candidateSets with
  | [] -> failwith "No corners"
  | a::q ->
      let intersection = List.fold_left IntSet.inter a q in
      if IntSet.is_empty intersection then failwith "Unexpected"
      else IntSet.min_elt intersection

(* Down below is Claude's implementation of my shaky triangulation id
   that actually appears not to work exactly (multiple triangulated possible results)*)
let part2_distances arr target =
  let d1 = computeManhattanDistance 1 arr
  and d2 = computeManhattanDistance 2 arr
  and d3 = computeManhattanDistance 3 arr in
  let r1 = d1.(target - 1) and r2 = d2.(target - 1) and r3 = d3.(target - 1) in
  let (x1, y1) = (47, 30) and (x2, y2) = (29, 59) and (x3, y3) = (56, 35) in
  let dist (x, y) (a, b) = abs (x - a) + abs (y - b) in
  let candidates =
    List.concat_map (fun dx ->
        let rest = r1 - abs dx in
        let ys = if rest = 0 then [y1] else [y1 + rest; y1 - rest] in
        List.map (fun y -> (x1 + dx, y)) ys)
      (List.init (2 * r1 + 1) (fun i -> i - r1))
  in
  List.filter (fun p -> dist p (x2, y2) = r2 && dist p (x3, y3) = r3) candidates

let () = 
  let arr = readDataToArray "data.txt" in
  let arrNotOriented = toNotOriented arr in
  let res = findMid arrNotOriented in
  print_int res;
  print_newline ();
  List.iter (fun (x, y) -> Printf.printf "%d,%d\n" x y)
  (part2_distances arr 2026)

