let parseLine line =
  int_of_string line

let readDataToIntList filename =
  let input = open_in filename in
  let rec build_list acc = 
    try
      let n = parseLine (input_line input) in
      build_list (n::acc)
    with End_of_file ->
      acc;
  in
  let res = build_list [] in
  close_in input;
  res

module IntMap = Map.Make (Int)

let count_occ list = 
  let n = List.length list in
  let occ = Array.make n 0 in
  let rec consume idx = function
    | idxMap, []  -> idxMap, occ
    | idxMap, h::q -> 
        match IntMap.find_opt h idxMap with
          | None -> 
              let map = IntMap.add h idx idxMap in
              occ.(idx) <- 1;
              consume (idx +1) (map, q)
          | Some k ->
              occ.(k) <- occ.(k) + 1;
              consume idx (idxMap, q)
  in consume 0 (IntMap.empty, list)

let threeMax occ = 
  Array.fold_left 
    (fun acc i -> 
      let m1, m2, m3, idx = acc in
      if i >= occ.(m1) then
        (idx, m1, m2, idx + 1)
      else if i >= occ.(m2) then
        (m1, idx, m2, idx +1)
      else if i >= occ.(m3) then 
        (m1, m2, idx, idx +1)
      else
        (m1, m2, m3, idx +1))
    (0, 0, 0, 0)
    occ

let threeMin occ = 
  Array.fold_left 
    (fun acc i -> 
      let m1, m2, m3, idx = acc in
      if i == 0 then
        (m1, m2, m3, idx +1)
      else if i <= occ.(m1) then
        (idx, m1, m2, idx + 1)
      else if i <= occ.(m2) then
        (m1, idx, m2, idx +1)
      else if i <= occ.(m3) then 
        (m1, m2, idx, idx +1)
      else
        (m1, m2, m3, idx +1))
    (0, 0, 0, 0)
    occ

let find_key_by_value value idxMap =
  match List.find_opt (fun (_, v) -> v = value) (IntMap.bindings idxMap) with
    | Some (key, _) -> Some key
    | None -> None

let computeRes idxFinder idxMap occ =
  let m1, m2, m3, _ = idxFinder occ in
  let v1 = find_key_by_value m1 idxMap in
  let v2 = find_key_by_value m2 idxMap in
  let v3 = find_key_by_value m3 idxMap in
  match v1, v2, v3 with
    | Some id1, Some id2, Some id3 -> id1 * id2 * id3
    | _ -> raise Not_found

let () =
  let l = readDataToIntList "data.txt" in
  let idxMap, occ = count_occ l in
  let resMax = computeRes threeMax idxMap occ in
  print_int(resMax);
  print_newline();
  let resMin = computeRes threeMin idxMap occ in
  print_int(resMin)

