type descriptor = At of int*int | From of string*int*int | Between of string*string

let parseLine line : string * descriptor =
  let words = String.split_on_char ' ' line |> List.filter (fun s -> s <> "")
  in
  let parseCoords s = match String.split_on_char ',' s with
    | [x; y] -> int_of_string x, int_of_string y
    | _ -> failwith "Invalid coordinates"
  in
  match words with
    | [name; "is"; "at"; coords] -> let x, y = parseCoords coords in
                                      name, At (x, y)
    | [name; "is"; coords; "from"; origin] -> let dx, dy = parseCoords coords in
                                                name, From (origin, dx, dy)
    | [name; "is"; "between"; first; "and"; second] -> name, Between (first, second)
    | _ -> failwith ("Invalid line: " ^ line)

module  StringMap = Map.Make(String)
let readDataToMap filename =
  let input = open_in filename in
    let rec build accMap =
    try
      let key, desc = parseLine (input_line input) in
      build (StringMap.add key desc accMap)
    with
    | End_of_file -> accMap
  in let data = build StringMap.empty in
  close_in input;
  data


let unfoldTarget target map =
  let rec unfold = function
    | Between (a,b) -> let xA, yA = unfold (StringMap.find a map) in
                       let xB, yB = unfold (StringMap.find b map) in
                        ((xA + xB)/2, (yA + yB)/2)
    | From (a, x, y) -> let xA, yA = unfold (StringMap.find a map) in
                        (xA + x, yA + y)
    | At (x,y) -> (x,y)
in unfold (StringMap.find target map)

(* To fix, doesn't generate evry position...*)
let unfoldAnyTarget target map =
  let add name pos posMap = StringMap.add name pos posMap
  in
  let rec propagate posMap =
    let next = StringMap.fold
          (fun name desc accPosMap -> match desc with
                | At (x,y) -> add name (x,y) accPosMap
                | From (ori,x,y) -> (match StringMap.find_opt ori accPosMap,
                                          StringMap.find_opt name accPosMap with
                                      | Some (dx,dy), _ -> add name (x+dx,y+dy) accPosMap
                                      | _, Some (dx,dy) -> add ori (dx-x,dy-y) accPosMap
                                      | _ -> accPosMap)
                | Between (a,b) -> (match StringMap.find_opt a accPosMap,
                                    StringMap.find_opt b accPosMap,
                                    StringMap.find_opt name accPosMap with
                                      | Some (xA,yA), Some (xB,yB), _ -> add name ((xA+xB)/2, (yA+yB)/2) accPosMap
                                      | _, Some (xB,yB), Some (x,y) -> add a (2*x-xB,2*y-yB) accPosMap
                                      | Some (xA,yA), _, Some (x,y) -> add b (2*x-xA,2*y-yA) accPosMap
                                      | _ -> accPosMap))
            map posMap 
  in
    if next = posMap then
      match StringMap.find_opt target next with
      | Some pos -> pos
      | None -> failwith ("Could not determine position of " ^ target)
    else
      match StringMap.find_opt target next with
      | Some pos -> pos
      | None -> propagate next
  in
  propagate StringMap.empty

let () = 
  let map = readDataToMap "data.txt" in
  let res = unfoldTarget "SHOVEL" map in
  Printf.printf "%d,%d\n" (fst res) (snd res);
  let res2 = unfoldAnyTarget "X" map in
  Printf.printf "%d,%d\n" (fst res2) (snd res2);


