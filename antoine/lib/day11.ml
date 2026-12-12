let parse file = In_channel.with_open_text file In_channel.input_lines

let update_acc acc instruction =
  match String.split_on_char ' ' instruction with
  | [ "acc"; "="; "acc"; "+"; x; "if"; "acc"; "<"; y ] ->
      if acc < int_of_string y then acc + int_of_string x else acc
  | [ "acc"; "="; "acc"; "+"; x; "if"; "acc"; ">"; y ] ->
      if acc > int_of_string y then acc + int_of_string x else acc
  | [ "acc"; "="; x; "-"; "acc"; "if"; "acc"; "<"; y ] ->
      if acc < int_of_string y then int_of_string x - acc else acc
  | [ "acc"; "="; x; "-"; "acc"; "if"; "acc"; ">"; y ] ->
      if acc > int_of_string y then int_of_string x - acc else acc
  | [ "acc"; "="; "acc"; "+"; x ] -> acc + int_of_string x
  | [ "acc"; "="; x; "-"; "acc" ] -> int_of_string x - acc
  | _ -> acc

let compute start file = file |> parse |> List.fold_left update_acc start

(*part 2*)

(*
let update_intervals interval_left interval_right cnstrnt =
  match cnstrnt with
  | [ "<"; y ] -> (interval_left, min interval_right (int_of_string y - 1))
  | [ "<="; y ] -> (interval_left, min interval_right (int_of_string y))
  | [ ">"; y ] -> (max interval_left (int_of_string y + 1), interval_right)
  | [ ">="; y ] -> (max interval_left (int_of_string y), interval_right)
  | _ -> (interval_left, interval_right)

let check_interval interval_left interval_right = interval_right < interval_left
*)

let check_value x instructions visited =
  (*Format.printf "TEST %d\n" x;*)
  (not (List.mem x visited))
  && instructions |> List.fold_left update_acc x = 2026

let compute_invert2 acc file =
  let instructions_og = file |> parse in
  let instructions =
    List.fold_left
      (fun instructions_list instruction ->
        String.split_on_char ' ' instruction :: instructions_list)
      [] instructions_og
  in
  let visited = ref [] in
  let memo = Hashtbl.create 256 in
  (*instructions déjà reverse + split_on_char déjà fait*)
  let rec aux acc_val instructions i =
    let key = (acc_val, i) in
    if Hashtbl.mem memo key then Hashtbl.find memo key
    else
      let result =
        match instructions with
        | [ "acc"; "="; "acc"; "+"; x; "if"; "acc"; "<"; y ] :: q ->
            let x2 = int_of_string x in
            let y2 = int_of_string y in
            let acc_before = acc_val - x2 in

            let rthen =
              if acc_before < y2 then aux acc_before q (i + 1) else 0
            in

            let relse = if acc_val >= y2 then aux acc_val q (i + 1) else 0 in

            rthen + relse
        | [ "acc"; "="; "acc"; "+"; x; "if"; "acc"; ">"; y ] :: q ->
            let x2 = int_of_string x in
            let y2 = int_of_string y in
            let acc_before = acc_val - x2 in

            let rthen =
              if acc_before > y2 then aux acc_before q (i + 1) else 0
            in

            let relse = if acc_val <= y2 then aux acc_val q (i + 1) else 0 in

            rthen + relse
        | [ "acc"; "="; x; "-"; "acc"; "if"; "acc"; "<"; y ] :: q ->
            let x2 = int_of_string x in
            let y2 = int_of_string y in
            let acc_before = x2 - acc_val in

            let rthen =
              if acc_before < y2 then aux acc_before q (i + 1) else 0
            in

            let relse = if acc_val >= y2 then aux acc_val q (i + 1) else 0 in

            rthen + relse
        | [ "acc"; "="; x; "-"; "acc"; "if"; "acc"; ">"; y ] :: q ->
            let x2 = int_of_string x in
            let y2 = int_of_string y in
            let acc_before = x2 - acc_val in

            let rthen =
              if acc_before > y2 then aux acc_before q (i + 1) else 0
            in

            let relse = if acc_val <= y2 then aux acc_val q (i + 1) else 0 in

            rthen + relse
        | [ "acc"; "="; "acc"; "+"; x ] :: q ->
            aux (acc_val - int_of_string x) q (i + 1)
        | [ "acc"; "="; x; "-"; "acc" ] :: q ->
            aux (int_of_string x - acc_val) q (i + 1)
        | [] ->
            if check_value acc_val instructions_og !visited then begin
              visited := acc_val :: !visited;
              1
            end
            else 0
        | _ -> failwith "ERROR"
      in
      Hashtbl.add memo key result;
      result
  in
  aux acc instructions 0
