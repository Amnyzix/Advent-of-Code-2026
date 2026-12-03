let arr_from_file file =
  Array.of_list (In_channel.with_open_text file In_channel.input_lines)

let parse input =
  input |> String.trim |> String.split_on_char '\n' |> Array.of_list

let next_trees arr i =
  let rec aux l cpt =
    if cpt >= String.length arr then l
    else
      begin if arr.[cpt] = '#' then aux (cpt :: l) (cpt + 1) else aux l (cpt + 1)
      end
  in
  aux [] i

let compute_partial_squares l arr i j =
  let rec aux l =
    match l with
    | t :: q ->
        if
          i + t - j < Array.length arr
          && arr.(i + t - j).[j] = '#'
          && arr.(i + t - j).[t] = '#'
        then 1 + aux q
        else 0 + aux q
    | [] -> 0
  in
  aux l

let compute_squares arr =
  let cpt = ref 0 in
  for i = 0 to Array.length arr - 1 do
    for j = 0 to String.length arr.(i) - 1 do
      if arr.(i).[j] = '#' then begin
        let next_trees = next_trees arr.(i) (j + 1) in
        cpt := !cpt + compute_partial_squares next_trees arr i j
      end
    done
  done;
  !cpt

(*Part 2*)
let has_tree arr (i, j) =
  0 <= i
  && i < Array.length arr
  && 0 <= j
  && j < String.length arr.(i)
  && arr.(i).[j] = '#'

let is_square (i1, j1) (i2, j2) arr =
  let di = i2 - i1 in
  let dj = j2 - j1 in

  (*+90 degrees*)
  let i3, j3 = (i1 - dj, j1 + di) in
  let i4, j4 = (i2 - dj, j2 + di) in

  (*-90 degrees*)
  let i5, j5 = (i1 + dj, j1 - di) in
  let i6, j6 = (i2 + dj, j2 - di) in

  let cpt = ref 0 in
  if has_tree arr (i3, j3) && has_tree arr (i4, j4) then cpt := !cpt + 1;

  if has_tree arr (i5, j5) && has_tree arr (i6, j6) then cpt := !cpt + 1;

  !cpt

let compute_squares_rotated arr =
  let all_trees = ref [] in

  for i = 0 to Array.length arr - 1 do
    for j = 0 to String.length arr.(i) - 1 do
      if arr.(i).[j] = '#' then all_trees := (i, j) :: !all_trees
    done
  done;

  let rec pairs l cpt arr =
    match l with
    | t :: q ->
        let new_cpt =
          List.fold_left (fun acc x -> acc + is_square t x arr) cpt q
        in
        pairs q new_cpt arr
    | [] -> cpt
  in

  pairs !all_trees 0 arr / 4
