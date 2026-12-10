let parse_2Darr file =
  let l = In_channel.with_open_text file In_channel.input_lines in
  let arr = Array.make_matrix (List.length l) (String.length (List.hd l)) '.' in
  let rec aux l j =
    match l with
    | t :: q ->
        String.iteri (fun i c -> if c <> '.' then arr.(j).(i) <- c) t;
        aux q (j + 1)
    | [] -> ()
  in
  aux l 0;
  arr

let show_arr2D arr =
  let n = Array.length arr in
  let m = Array.length arr.(0) in
  for i = 0 to m - 1 do
    for j = 0 to n - 1 do
      Format.printf "%c" arr.(i).(j)
    done;
    Format.printf "\n"
  done

let get_ms symbol =
  match symbol with
  | '|' -> 2
  | '-' -> 3
  | 'F' -> 5
  | '7' -> 7
  | 'L' -> 11
  | 'J' -> 13
  | _ -> 0

let fold_lefti f init arr =
  let n = Array.length arr in
  let rec aux acc i = if i < n then aux (f acc i arr.(i)) (i + 1) else acc in
  aux init 0

let compute_ms arr =
  fold_lefti
    (fun acc i x ->
      fold_lefti (fun acc j y -> acc + (get_ms y * (1 + i + (1000 * j)))) acc x)
    0 arr

type dir = Up | Down | Left | Right

let get_dirs i j arr n m =
  let cannot_be_up = [ '-'; 'J'; 'L' ] in
  let cannot_be_down = [ '-'; '7'; 'F' ] in
  let cannot_be_left = [ '|'; '7'; 'J' ] in
  let cannot_be_right = [ '|'; 'F'; 'L' ] in

  let up =
    if i > 0 && not (List.mem arr.(i - 1).(j) cannot_be_up) then arr.(i - 1).(j)
    else '#'
  in
  let down =
    if i < n - 1 && not (List.mem arr.(i + 1).(j) cannot_be_down) then
      arr.(i + 1).(j)
    else '#'
  in
  let left =
    if j > 0 && not (List.mem arr.(i).(j - 1) cannot_be_left) then
      arr.(i).(j - 1)
    else '#'
  in
  let right =
    if j < m - 1 && not (List.mem arr.(i).(j + 1) cannot_be_right) then
      arr.(i).(j + 1)
    else '#'
  in

  [ (Up, up); (Down, down); (Left, left); (Right, right) ]

let find_symbol i j arr n m =
  let dirs = get_dirs i j arr n m in

  let forced =
    List.filter_map
      (fun (d, c) -> if c <> '#' && c <> '.' then Some d else None)
      dirs
  in
  let possible =
    List.filter_map (fun (d, c) -> if c <> '#' then Some d else None) dirs
  in
  let symbols =
    if List.length forced = 2 then Some forced
    else if List.length possible = 2 then Some possible
    else None
  in

  match symbols with
  | Some [ Up; Down ] -> '|'
  | Some [ Up; Left ] -> 'J'
  | Some [ Up; Right ] -> 'L'
  | Some [ Down; Left ] -> '7'
  | Some [ Down; Right ] -> 'F'
  | Some [ Left; Right ] -> '-'
  | _ -> '.'

let rebuild arr =
  let n = Array.length arr in
  let m = Array.length arr.(0) in

  let rec build i j =
    if i < 0 || i >= n || j < 0 || j >= m then ()
    else if arr.(i).(j) = '.' then begin
      let sym = find_symbol i j arr n m in
      if sym <> '.' then begin
        arr.(i).(j) <- sym;
        build (i - 1) j;
        build (i + 1) j;
        build i (j - 1);
        build i (j + 1)
      end
    end
  in

  for i = 0 to n - 1 do
    for j = 0 to m - 1 do
      if arr.(i).(j) = '.' then build i j
    done
  done;
  arr

let compute file =
  let arr = parse_2Darr file in
  let arr = rebuild arr in
  (*show_arr2D arr;*)
  compute_ms arr

(*Part 2*)
(*Should work but takes too much time to execute. 
Idea : cut useless branch when we can. How? -> don't know yet*)
exception Contradiction

let find_symbol2 i j arr n m =
  let dirs = get_dirs i j arr n m in

  let forced =
    List.filter_map
      (fun (d, c) -> if c <> '#' && c <> '.' then Some d else None)
      dirs
  in
  let possible =
    List.filter_map (fun (d, c) -> if c <> '#' then Some d else None) dirs
  in

  let l_forced = List.length forced in

  let l_possible = List.length possible in

  if l_forced > 2 then raise Contradiction;

  if l_possible < 2 then raise Contradiction;

  let symbols =
    if l_forced = 2 then Some forced
    else if l_possible = 2 then Some possible
    else None
  in

  match symbols with
  | Some [ Up; Down ] -> '|'
  | Some [ Up; Left ] -> 'J'
  | Some [ Up; Right ] -> 'L'
  | Some [ Down; Left ] -> '7'
  | Some [ Down; Right ] -> 'F'
  | Some [ Left; Right ] -> '-'
  | _ -> '.'

let rebuild2 arr =
  let n = Array.length arr in
  let m = Array.length arr.(0) in
  let rec build i j =
    if i < 0 || i >= n || j < 0 || j >= m then ()
    else if arr.(i).(j) = '.' then
      begin try
        let sym = find_symbol2 i j arr n m in
        if sym <> '.' then begin
          arr.(i).(j) <- sym;
          build (i - 1) j;
          build (i + 1) j;
          build i (j - 1);
          build i (j + 1)
        end
      with Contradiction -> raise Contradiction
      end
  in

  for i = 0 to n - 1 do
    for j = 0 to m - 1 do
      if arr.(i).(j) = '.' then build i j
    done
  done;
  arr

let find_first_dot arr =
  let n = Array.length arr in
  let m = Array.length arr.(0) in
  let rec aux i j =
    match (i, j) with
    | i, _ when i = n -> None
    | i, j when j = m -> aux (i + 1) 0
    | i, j -> if arr.(i).(j) = '.' then Some (i, j) else aux i (j + 1)
  in
  aux 0 0

let get_traces arr =
  Array.fold_left
    (fun acc x ->
      Array.fold_left (fun acc y -> if y <> '#' then acc + 1 else acc) acc x)
    0 arr

let new_ij dir i j =
  match dir with
  | Up -> (i - 1, j)
  | Down -> (i + 1, j)
  | Left -> (i, j - 1)
  | Right -> (i, j + 1)

let is_single_loop arr =
  let traces = get_traces arr in
  let n = Array.length arr in
  let m = Array.length arr.(0) in

  let start =
    let res = ref None in
    for i = 0 to n - 1 do
      for j = 0 to m - 1 do
        if !res = None && arr.(i).(j) <> '#' then res := Some (i, j)
      done
    done;
    !res
  in

  match start with
  | None -> true
  | Some (si, sj) ->
      let rec aux i j cpt dir =
        if i < 0 || i >= n || j < 0 || j >= m then false
        else if i = si && j = sj then traces - cpt = 0
        else
          match arr.(i).(j) with
          | '|' when dir = Up || dir = Down ->
              let i, j = new_ij dir i j in
              aux i j (cpt + 1) dir
          | '-' when dir = Left || dir = Right ->
              let i, j = new_ij dir i j in
              aux i j (cpt + 1) dir
          | 'F' when dir = Left ->
              let i, j = new_ij Down i j in
              aux i j (cpt + 1) Down
          | 'F' when dir = Up ->
              let i, j = new_ij Right i j in
              aux i j (cpt + 1) Right
          | 'J' when dir = Down ->
              let i, j = new_ij Left i j in
              aux i j (cpt + 1) Left
          | 'J' when dir = Right ->
              let i, j = new_ij Up i j in
              aux i j (cpt + 1) Up
          | 'L' when dir = Left ->
              let i, j = new_ij Up i j in
              aux i j (cpt + 1) Up
          | 'L' when dir = Down ->
              let i, j = new_ij Right i j in
              aux i j (cpt + 1) Right
          | '7' when dir = Right ->
              let i, j = new_ij Down i j in
              aux i j (cpt + 1) Down
          | '7' when dir = Up ->
              let i, j = new_ij Left i j in
              aux i j (cpt + 1) Left
          | _ -> false
      in
      if arr.(si).(sj) = 'F' then aux si (sj + 1) 1 Right else false

let exits = function
  | '|' -> [ Up; Down ]
  | '-' -> [ Left; Right ]
  | 'F' -> [ Down; Right ]
  | '7' -> [ Down; Left ]
  | 'L' -> [ Up; Right ]
  | 'J' -> [ Up; Left ]
  | _ -> []

let create_candidates i j arr =
  let n = Array.length arr in
  let m = Array.length arr.(0) in
  let dirs = get_dirs i j arr n m in

  let forced =
    List.filter_map
      (fun (d, c) -> if c <> '#' && c <> '.' then Some d else None)
      dirs
  in
  let possible =
    List.filter_map (fun (d, c) -> if c <> '#' then Some d else None) dirs
  in

  let is_valid sym =
    let e = exits sym in
    List.for_all (fun d -> List.mem d e) forced
    && List.for_all (fun d -> List.mem d possible) e
  in
  List.filter is_valid [ '|'; '-'; 'F'; '7'; 'L'; 'J' ]

let rec solve arr =
  match find_first_dot arr with
  | None -> if is_single_loop arr then Some arr else None
  | Some (i, j) ->
      let candidates = create_candidates i j arr in

      let rec try_candidates = function
        | [] -> None (*Impasse*)
        | t :: q -> (
            let copy = Array.map Array.copy arr in
            copy.(i).(j) <- t;
            match rebuild2 copy with
            | exception Contradiction -> try_candidates q
            | _ -> (
                match solve copy with
                | Some solution -> Some solution
                | None -> try_candidates q))
      in
      try_candidates candidates

let compute2 file =
  let arr = parse_2Darr file in
  let arr = rebuild arr in
  (*show_arr2D arr;*)
  let arr = solve arr in
  match arr with
  | Some solution -> compute_ms solution
  | None -> failwith "invalid circuit"
