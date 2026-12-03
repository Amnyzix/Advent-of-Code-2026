let parseLine line =
  List.of_seq (String.to_seq line)

let readDataToCharList filename =
  let input = open_in filename in
  let rec build_list acc = 
    try
      let n = parseLine (input_line input) in
      build_list (n@acc)
    with End_of_file ->
      acc;
  in
  let res = build_list [] in
  close_in input;
  res

let make_single_pattern =
  ['r'; 'o'; 'y'; 'g'; 'b'; 'v']

let n = List.length make_single_pattern

module CharMap = Map.Make (Char)

let patternIdx =
  let map, _ =
  List.fold_left 
   (fun acc c -> 
      let m, idx = acc in
        (CharMap.add c idx m, idx + 1))
    (CharMap.empty, 0) make_single_pattern
  in map
let getAbsoluteNextDist current next = 
  if current = next then n
  else
    let idx_current =  CharMap.find current patternIdx in
    let idx_next =  CharMap.find next patternIdx in
    (n - idx_current + idx_next) mod n

let computeDist list =
  List.fold_left (
    fun acc next -> 
      let dist, current = acc in 
      (dist + (getAbsoluteNextDist current next), next)) (0, 'r') list


(* PART 2 *)
let distFromR = 
  CharMap.update 'r' (function
  | _ -> Some n ) patternIdx

let rearranged list =
  List.fast_sort (fun c1 c2 -> (CharMap.find c2 distFromR) - (CharMap.find c1 distFromR)) list


let () =
  let l = readDataToCharList "data.txt" in
  let res, _ = computeDist l in
  print_int res;
  print_newline ();
  let res2, _ = computeDist (rearranged l) in
  print_int res2

