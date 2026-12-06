let press_int x initial_value = (initial_value * 10) + x (*add x at right*)
let press_mult x initial_value = x * initial_value

let press_div x initial_value =
  if x <> 0 then initial_value / x else initial_value

let rec pow a = function
  | 0 -> 1
  | 1 -> a
  | n ->
      if n mod 2 = 0 then pow (a * a) (n / 2) else a * pow (a * a) ((n - 1) / 2)

let list_to_int l =
  let rec aux l acc =
    match l with t :: q -> (t * pow 10 acc) + aux q (acc + 1) | [] -> 0
  in
  aux l 0

let rec show_list l =
  match l with
  | t :: q ->
      Format.printf "%d" t;
      show_list q
  | [] -> print_newline ()

let press_oct initial_value =
  let rec aux l value =
    let r_test = value / 8 in
    let q_test = value mod 8 in
    if r_test = 0 then q_test :: l else aux (q_test :: l) r_test
  in
  let l = aux [] initial_value in
  list_to_int (List.rev l)

let press_bksp initial_value =
  press_div 10 initial_value (*integer div by 10 = remove rightmost digit*)

let press_change x y initial_value =
  string_of_int initial_value
  |> String.map (fun c -> if c = x then y else c)
  |> int_of_string

let to_int x =
  match x with
  | '1' -> 1
  | '2' -> 2
  | '3' -> 3
  | '4' -> 4
  | '5' -> 5
  | '6' -> 6
  | '7' -> 7
  | '8' -> 8
  | '9' -> 9
  | _ -> 0

let press_button button initial_value =
  match button with
  | x when String.length x = 1 -> press_int (int_of_string x) initial_value
  | "" -> initial_value
  | x when x.[0] = '*' -> press_mult (to_int x.[1]) initial_value
  | x when x.[0] = '/' -> press_div (to_int x.[1]) initial_value
  | "oct" -> press_oct initial_value
  | "bksp" -> press_bksp initial_value
  | x when String.length x = 4 && x.[1] = '-' && x.[2] = '>' ->
      press_change x.[0] x.[3]
        initial_value (*check -> but it's not necessary in reality*)
  | _ -> initial_value (*just for complete pattern matching, should not occurs*)

let press_combination l =
  let rec aux l value =
    match l with t :: q -> aux q (press_button t value) | [] -> value
  in
  aux l 0

let can_begin s =
  match s with
  | x when String.length x = 1 -> true
  | x when String.length x = 4 && x.[0] = '0' -> true
  | _ -> false

let strip_ends s =
  let len = String.length s in
  String.sub s 1 (len - 2)

let list_from_file file =
  In_channel.with_open_text file In_channel.input_lines
  |> List.concat_map (fun line ->
      String.split_on_char ' ' line
      |> List.map (fun s -> if String.contains s '[' then strip_ends s else s))

let rec print_string_list l =
  match l with
  | t :: q ->
      print_endline t;
      print_string_list q
  | [] -> print_newline ()

let all_pairs l = List.concat_map (fun x -> List.map (fun y -> [ x; y ]) l) l

let all_triplets l =
  List.concat_map
    (fun x -> List.concat_map (fun y -> List.map (fun z -> [ x; y; z ]) l) l)
    l

let add_unique l =
  let rec aux l to_exclude =
    match l with
    | [] -> 0
    | t :: q when List.mem t to_exclude -> aux q to_exclude
    | t :: q -> t + aux q (t :: to_exclude)
  in
  aux l []

let get_combinations file =
  let l = list_from_file file in
  let all_triplets = all_triplets l in
  let rec aux l =
    match l with t :: q -> press_combination t :: aux q | [] -> []
  in
  add_unique (aux all_triplets)

(*Part 2*)
module IntSet = Set.Make (Int)

let get_combinations2 file =
  let l = list_from_file file in

  let new_state = IntSet.empty in
  let new_state = ref (IntSet.add 0 new_state) in

  let visited = ref IntSet.empty in

  while not (IntSet.is_empty !new_state) do
    let next_state = ref IntSet.empty in
    IntSet.iter
      (fun state ->
        List.iter
          (fun button ->
            let x = press_button button state in
            if x < 10000 && not (IntSet.mem x !visited) then begin
              next_state := IntSet.add x !next_state;
              visited := IntSet.add x !visited
            end)
          l)
      !new_state;
    new_state := !next_state
  done;
  IntSet.fold ( + ) !visited 0
