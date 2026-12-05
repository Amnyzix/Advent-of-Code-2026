type ops = Push of int | Multiply of int | Divide of int | 
            Replace of int * int | Oct | Bksp

let opsFromString = function
  | "oct" -> Oct
  | "bksp" -> Bksp
  | s -> let offset = int_of_char '0' in
         let toInt c = Char.code c - offset in 
         if String.contains s '>' then Replace (toInt s.[0], toInt s.[3]) 
         else if String.contains s '/' then Divide (toInt s.[1])
         else if String.contains s '*' then Multiply (toInt s.[1])
         else Push (toInt s.[0])

let parseLine line =
  let re = Str.regexp {|\[\([^]]*\)\]|} in
  let rec loop pos acc =
    try 
      let start = Str.search_forward re line pos in
      let next = Str.match_end () in
      let matched = String.sub line (start + 1) (next - (start + 1) - 1)  in
      let safe_next = if next=pos then next+1 else next in
      loop safe_next ((opsFromString matched)::acc) 
    with
      | Not_found -> List.rev acc
  in loop 0 []

let readDataToOps filename =
  let input = open_in filename in
  let rec build_list acc =
    try
      let l = parseLine (input_line input) in
      build_list l (*just one line*)
    with
    | End_of_file -> acc
  in
  let lines = build_list [] in
  close_in input;
  lines

let applyOps i = function
  | Push j -> if i=0 then j else  i*10 + j
  | Multiply j -> i*j
  | Divide j -> let fi = float_of_int i and fj = float_of_int j in
                let q = fi/.fj in int_of_float (floor q)
  | Replace (j,k) ->let s = string_of_int i in
                    let from_char = Char.chr (Char.code '0' + j) in
                    let to_char = Char.chr (Char.code '0' + k) in
                    int_of_string (String.map (fun c -> if c = from_char then to_char else c) s)
  | Oct -> int_of_string (Printf.sprintf "%o" i)
  | Bksp -> let s = string_of_int i in
            let n = String.length s in
            if n <= 1 then 0 
            else int_of_string (String.sub s  0 (n - 1))

let applyOpsWithMaxDigits i op max = 
  let n = applyOps i op in
  if n |> string_of_int |> String.length > max then i else n

let isStartOp = function
  | Push _ -> true
  | Replace (i,j) when i=0 -> true
  | _ -> false 

module IntSet = Set.Make (Int)
let allNumberGenerator nbBtnpress opList =
  let rec makeStartNumbers acc = function
    | [] -> acc
    | a::q -> if isStartOp a then makeStartNumbers ((applyOps 0 a)::acc) q
              else makeStartNumbers acc q
  in 
  let startNumbers = makeStartNumbers [] opList in
  let rec applyWhile set = function
    | b when b >= 3 -> set
    | b -> applyWhile (
            IntSet.fold 
            (fun x acc-> 
              List.fold_left 
                (fun subAcc op -> IntSet.add (applyOps x op) subAcc)
                   acc opList)
            set set
                      ) (b+1)
  in applyWhile (IntSet.of_list startNumbers) 1

let allNumberGenerator2 maxDigits opList  =
  let rec makeStartNumbers acc = function
    | [] -> acc
    | a::q -> if isStartOp a then makeStartNumbers ((applyOps 0 a)::acc) q
              else makeStartNumbers acc q
  in 
  let startNumbers = makeStartNumbers [] opList in
  let rec applyWhile set = function
    | [] -> set
    | op::q -> let newSet, isNewNumber = 
            begin
            IntSet.fold 
            (fun x acc-> 
              let accSet, stop = acc in
              let n = applyOpsWithMaxDigits x op maxDigits in
               ((IntSet.add n accSet), stop || not (IntSet.mem n accSet)))
             set (set, false)
            end
           in if isNewNumber then applyWhile newSet opList else applyWhile newSet q 
  in applyWhile (IntSet.of_list startNumbers) opList

let computeRes intSet =
  intSet |> IntSet.elements |> List.fold_left (fun acc v -> acc+v) 0  


(*
  compile with str.cma
  ex : ocamlc str.cma generator.ml -o generator
*)
let () = 
  let ops = readDataToOps "data.txt" in
  let res = computeRes (allNumberGenerator 3 ops) in
  print_int res;
  print_newline ();
  let res2 = computeRes (allNumberGenerator2 4 ops) in
  print_int res2;
  print_newline ();

