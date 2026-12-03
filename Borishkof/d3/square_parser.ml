let parseLine line =
  let temp = Array.of_seq (String.to_seq line) in
  Array.map (function
    | '#' -> 1
    | _ -> 0 ) temp
  

let readDataToMatrix filename =
  let input = open_in filename in
  let rec build_list acc =
    try
      let row = parseLine (input_line input) in
      build_list (row :: acc)
    with
    | End_of_file -> List.rev acc
  in
  let rows = build_list [] in
  close_in input;
  Array.of_list rows

let isSquare i j k mtx = 
let m = Array.length mtx.(0) in
let c = k-i in
if j+c < m then
  mtx.(i).(j+c) = 1 && mtx.(k).(j+c) = 1
else
  false

let squaresFrom i j mtx =
  let n = Array.length mtx in
  let rec down k acc =
    if k >= n then acc
    else if mtx.(k).(j) = 1 && isSquare i j k mtx then down (k+1) (acc+1)
    else down (k+1) acc
  in down (i+1) 0

let angularSquaresFrom i j mtx = 
  let n = Array.length mtx in
  let m = Array.length mtx.(0) in
  let rec allAngles = function
    | k, l, acc when l < 0 -> acc
    | k, l, acc when k >= n -> allAngles (i+1, l-1, acc)
    | k, l, acc when mtx.(k).(l) = 0 -> allAngles (k+1, l, acc)
    | k, l, acc ->
      let back_down = k - i in
      let back_left = j - l in
      if j + back_down < m && i + back_left < n && mtx.(i + back_left).(j + back_down ) = 1 then
        begin
          if l + back_down < m && k + back_left < n && mtx.(k + back_left).(l + back_down) = 1 then
            allAngles (k+1, l, acc+1)
          else
            allAngles (k+1, l, acc)
        end
      else
        allAngles (k+1, l, acc)
  in allAngles (i+1, j-1, 0)

let allSquaresFrom i j mtx =
  (squaresFrom i j mtx) + (angularSquaresFrom i j mtx)


let countSquares squaresFromPos mtx =
  let n = Array.length mtx in
  let m = Array.length mtx.(0) in
  let rec parse = function
    | i, _, count when i >= n -> count
    | i, j, count when j >= m -> parse (i+1, 0, count)
    | i, j, count when mtx.(i).(j) = 0 -> parse (i, j+1, count)
    | i, j, count -> parse (i, j+1, count + squaresFromPos i j mtx)
  in parse (0, 0, 0)

let () = 
  let mtx = readDataToMatrix "data.txt" in
  let res = countSquares squaresFrom mtx in
  print_int res;
  print_newline ();
  let res2 = countSquares allSquaresFrom mtx in
  print_int res2;
  print_newline ();

