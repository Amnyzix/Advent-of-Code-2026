let parseLine line =
  let len = String.length line in
  let clean =
    if len > 0 && line.[len - 1] = '\r' then
      String.sub line 0 (len - 1)
    else
      line
  in
  clean |> String.to_seq |> Array.of_seq

let readDataToMatrix filename =
  let input = open_in filename in
  let rec build acc =
    try
      let l = parseLine (input_line input) in
      build (l :: acc)
    with
    | End_of_file -> List.rev acc
  in
  let data = build [] |> Array.of_list in
  close_in input;
  data

let sizes mat =
  let n = Array.length mat in
  let m = if n = 0 then 0 else Array.length mat.(0) in
  n, m

let placeCorners mat =
  let n, m = sizes mat in
  if n > 0 && m > 0 then (
    if mat.(0).(0) = '.' then mat.(0).(0) <- 'F';
    if m > 1 && mat.(0).(m - 1) = '.' then mat.(0).(m - 1) <- '7';
    if n > 1 && mat.(n - 1).(0) = '.' then mat.(n - 1).(0) <- 'L';
    if n > 1 && m > 1 && mat.(n - 1).(m - 1) = '.' then mat.(n - 1).(m - 1) <- 'J'
  );
  mat

let connects tile dir = match tile, dir with
  | '|', 'U' | '|', 'D' -> true
  | '-', 'L' | '-', 'R' -> true
  | 'F', 'D' | 'F', 'R' -> true
  | '7', 'D' | '7', 'L' -> true
  | 'L', 'U' | 'L', 'R' -> true
  | 'J', 'U' | 'J', 'L' -> true
  | _ -> false

let shapeOfDirs dirs =
  let has d = List.mem d dirs in
  match has 'U', has 'D', has 'L', has 'R' with
  | true, true, false, false -> '|'
  | false, false, true, true -> '-'
  | false, true, false, true -> 'F'
  | false, true, true, false -> '7'
  | true, false, false, true -> 'L'
  | true, false, true, false -> 'J'
  | _ -> failwith "Invalid directions"

let addLines mat =
  let n, m = sizes mat in
  let directions =
    [ (-1, 0, 'U', 'D');
      (1, 0, 'D', 'U');
      (0, -1, 'L', 'R');
      (0, 1, 'R', 'L') ]
  in
  let rec propagate curMat =
    let newMat = Array.map Array.copy curMat in
    for i = 0 to n - 1 do
      for j = 0 to m - 1 do
        if curMat.(i).(j) = '.' then (
          let possible = ref [] in
          let required = ref [] in
          List.iter
            (fun (di, dj, dir, opposite) ->
              let ni = i + di in
              let nj = j + dj in
              if ni >= 0 && ni < n && nj >= 0 && nj < m then (
                let neighbour = curMat.(ni).(nj) in
                if neighbour = '.' then
                  possible := dir :: !possible
                else if connects neighbour opposite then (
                  possible := dir :: !possible;
                  required := dir :: !required
                )
              )
            )
            directions;
          let deduced =
            if List.length !required = 2 then
              !required
            else if List.length !possible = 2 then
              !possible
            else
              []
          in
          if List.length deduced = 2 then
            newMat.(i).(j) <- shapeOfDirs deduced
        )
      done
    done;
    if newMat = curMat then
      newMat
    else
      propagate newMat
  in
  propagate mat

let score = function
  | '|' -> 2
  | '-' -> 3
  | 'F' -> 5
  | '7' -> 7
  | 'L' -> 11
  | 'J' -> 13
  | _ -> 0

let computeScore mat =
  let n, m = sizes mat in
  let rec add acc (i, j) =
    if j = m then acc
    else if i = n then add acc (0, j + 1)
    else
      let s = score mat.(i).(j) in
      add (acc + s * (1 + i + 1000 * j)) (i + 1, j)
  in
  add 0 (0, 0)

let printMatrix mat =
  Array.iter
    (fun row ->
      Array.iter print_char row;
      print_newline ())
    mat

let () =
  let mat = readDataToMatrix "data.txt" in
  let mat = placeCorners mat in
  let mat = addLines mat in
  printMatrix mat;
  Printf.printf "Score: %d\n" (computeScore mat)