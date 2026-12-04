let parseLine line =
  line |> String.to_seq |> List.of_seq
  
  

let readDataToList filename =
  let input = open_in filename in
  let rec build_list acc =
    try
      let l = parseLine (input_line input) in
      build_list (l :: acc)
    with
    | End_of_file -> List.rev acc
  in
  let lines = build_list [] in
  close_in input;
  lines

module CharSet = Set.Make(Char)
let countDistinct barCode = 
  let rec aux = function
    | [], s ->  s |> CharSet.to_seq |> Seq.length
    | h::q, s when h<>'?' -> aux (q, CharSet.add h s)
    | h::q, s -> aux (q, s)
in aux (barCode, CharSet.empty)

exception FailCheck

let checkWindow windown l =
  let n = Array.length windown in
  let rec check = function
    | [], _ -> []
    | q, i when i >= n -> q
    | a::q, i ->
        if a = '?' || windown.(i) = a then
          check (q, i+1)
        else if windown.(i) = '?' then
          begin
          windown.(i) <- a;
          check (q, i+1)
          end
        else 
          raise FailCheck
  in check (l, 0)

let findMinSubSeq barCode =
  let distinct = countDistinct barCode in
  if distinct <= 1 then 1
  else
  let rec greedy d =
    let window = Array.make d '?' in
    let rec consume l =
      try
          match checkWindow window l with
            | [] -> d
            | q -> consume q
        with
          | FailCheck -> greedy (d+1)
    in consume barCode
  in greedy distinct

let computeRes barCodes =
  List.fold_left (fun acc barCode -> acc + (findMinSubSeq barCode)) 0 barCodes 

let mergeBarCodes barCodes =
  List.concat barCodes

let () = 
  let barCodes = readDataToList "data.txt" in
  let res = computeRes barCodes in
  print_int res;
  print_newline ();
  let res2 = barCodes |> mergeBarCodes |> findMinSubSeq  in
  print_int res2;
  print_newline ();

