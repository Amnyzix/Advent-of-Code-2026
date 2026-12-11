let parse file =
  let l = In_channel.with_open_text file In_channel.input_lines in

  let rec aux l acc matrices =
    match l with
    | t :: q when t <> "" -> aux q (t :: acc) matrices
    | _ :: q -> aux q [] (Array.of_list (List.rev acc) :: matrices)
    | [] -> Array.of_list (List.rev acc) :: matrices
  in
  aux l [] []

let fold_lefti f init arr =
  let n = Array.length arr in
  let rec aux acc i = if i < n then aux (f acc i arr.(i)) (i + 1) else acc in
  aux init 0

let fold_lefti_string f init arr =
  let n = String.length arr in
  let rec aux acc i = if i < n then aux (f acc i arr.[i]) (i + 1) else acc in
  aux init 0

let find_robots matrix =
  fold_lefti
    (fun acc i x ->
      fold_lefti_string
        (fun acc j y -> if y = '@' then (i, j) :: acc else acc)
        acc x)
    [] matrix

module Pos = struct
  type t = int * int

  let compare (x1, y1) (x2, y2) =
    match Int.compare x1 x2 with
    | 0 -> Int.compare y1 y2
    | comparison -> comparison
end

module PosSet = Set.Make (Pos)

exception FOUND of int

let bfs_matrix start_x start_y matrix =
  let queue = Queue.create () in
  Queue.add (start_x, start_y, 0) queue;
  let visited = ref PosSet.empty in
  try
    while not (Queue.is_empty queue) do
      let current_x, current_y, distance = Queue.pop queue in
      if matrix.(current_x).[current_y] = 'S' then
        raise_notrace (FOUND distance)
      else if not (PosSet.mem (current_x, current_y) !visited) then begin
        visited := PosSet.add (current_x, current_y) !visited;
        (*Up*)
        if matrix.(current_x).[current_y - 1] <> '#' then
          Queue.add (current_x, current_y - 1, distance + 1) queue;

        (*Left*)
        if matrix.(current_x - 1).[current_y] <> '#' then
          Queue.add (current_x - 1, current_y, distance + 1) queue;

        (*Right*)
        if matrix.(current_x + 1).[current_y] <> '#' then
          Queue.add (current_x + 1, current_y, distance + 1) queue;

        (*Down*)
        if matrix.(current_x).[current_y + 1] <> '#' then
          Queue.add (current_x, current_y + 1, distance + 1) queue
      end
    done;
    failwith
      ("SHELTER NOT FOUND" ^ string_of_int start_x ^ " " ^ string_of_int start_y)
  with FOUND distance -> distance

let get_total_instruction matrix robots =
  let rec aux l =
    match l with (xr, yr) :: qr -> bfs_matrix xr yr matrix + aux qr | [] -> 0
  in
  aux robots

let compute file =
  let matrix_list = parse file in
  let rec aux l =
    match l with
    | t :: q ->
        let robots = find_robots t in
        let x = get_total_instruction t robots in
        Format.printf "%d\n" x;
        x * aux q
    | [] -> 1
  in
  aux matrix_list
