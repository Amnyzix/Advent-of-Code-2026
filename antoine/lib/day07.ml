type instruction =
  | From of string * int * int
  | Between of string * string
  | At of int * int

let get_xy xy =
  (*l |> List.tl |> List.hd*)
  let l = String.split_on_char ',' xy in
  (List.hd l, List.hd (List.tl l))

let parse_file file =
  let l = In_channel.with_open_text file In_channel.input_lines in
  let instructions = Hashtbl.create 10 in

  let add location instr = Hashtbl.add instructions location instr in

  let rec aux l =
    match l with
    | t :: q -> (
        let instr = String.split_on_char ' ' t in
        match instr with
        | [ location; "is"; "at"; xy ] ->
            let x, y = get_xy xy in
            add location (At (int_of_string x, int_of_string y));
            aux q
        | [ location1; "is"; xy; "from"; location2 ] ->
            let x, y = get_xy xy in
            add location1 (From (location2, int_of_string x, int_of_string y));
            aux q
        | [ location1; "is"; "between"; location2; "and"; location3 ] ->
            add location1 (Between (location2, location3));
            aux q
        | _ -> aux q)
    | [] -> ()
  in
  aux l;
  instructions

let show_hashtbl h =
  Hashtbl.iter
    (fun key value ->
      match value with
      | From (location, x, y) ->
          Format.printf "%s is %d,%d from %s\n" key x y location
      | Between (location1, location2) ->
          Format.printf "%s is between %s and %s\n" key location1 location2
      | At (x, y) -> Format.printf "%s is at %d,%d\n" key x y)
    h

let middle_of (x1, y1) (x2, y2) = ((x1 + x2) / 2, (y1 + y2) / 2)

let exec_instruction instruction instructions =
  let find location =
    let result = Hashtbl.find_opt instructions location in
    match result with
    | Some instr -> instr
    | None -> failwith ("Location " ^ location ^ " not found in instructions")
  in

  let rec aux instr =
    match instr with
    | From (location, x, y) ->
        let x2, y2 = aux (find location) in
        (x2 + x, y2 + y)
    | Between (location1, location2) ->
        middle_of (aux (find location1)) (aux (find location2))
    | At (x, y) -> (x, y)
  in
  aux (Hashtbl.find instructions instruction)

let find_shovel file look_for =
  let instructions = parse_file file in
  exec_instruction look_for instructions

(*Part 2*)

(*B is dx,dy from A -> (B,A,dx,dy)*)
(*B is between A and C -> (B,A,C)*)
type rules =
  | From of string * string * int * int
  | Between of string * string * string

let parse_file2 file =
  let l = In_channel.with_open_text file In_channel.input_lines in
  let instructions = Hashtbl.create 10 in
  let known = Hashtbl.create 10 in

  let add_instructions location instr =
    let current =
      Option.value (Hashtbl.find_opt instructions location) ~default:[]
    in
    Hashtbl.replace instructions location (instr :: current)
  in

  let add_known location instr = Hashtbl.add known location instr in

  let rec aux l =
    match l with
    | t :: q -> (
        let instr = String.split_on_char ' ' t in
        match instr with
        | [ location; "is"; "at"; xy ] ->
            let x, y = get_xy xy in
            add_known location (int_of_string x, int_of_string y);
            aux q
        | [ location1; "is"; xy; "from"; location2 ] ->
            let x, y = get_xy xy in
            add_instructions location1
              (From (location1, location2, int_of_string x, int_of_string y));
            add_instructions location2
              (From (location1, location2, int_of_string x, int_of_string y));
            aux q
        | [ location1; "is"; "between"; location2; "and"; location3 ] ->
            add_instructions location1
              (Between (location1, location2, location3));
            add_instructions location2
              (Between (location1, location2, location3));
            add_instructions location3
              (Between (location1, location2, location3));
            aux q
        | _ -> aux q)
    | [] -> ()
  in
  aux l;
  (instructions, known)

let solve_linear_component look_for instructions known =
  (* 1. Collecter les inconnues et règles de la composante connexe de look_for *)
  let var_id = Hashtbl.create 64 in
  let rules_seen = Hashtbl.create 64 in
  let rules_list = ref [] in
  let q = Queue.create () in

  let register_var v =
    if (not (Hashtbl.mem known v)) && not (Hashtbl.mem var_id v) then (
      Hashtbl.add var_id v (Hashtbl.length var_id);
      Queue.push v q)
  in
  register_var look_for;

  while not (Queue.is_empty q) do
    let v = Queue.pop q in
    match Hashtbl.find_opt instructions v with
    | None -> ()
    | Some rs ->
        List.iter
          (fun r ->
            if not (Hashtbl.mem rules_seen r) then (
              Hashtbl.add rules_seen r ();
              rules_list := r :: !rules_list;
              match r with
              | From (b, a, _, _) ->
                  register_var b;
                  register_var a
              | Between (b, a, c) ->
                  register_var b;
                  register_var a;
                  register_var c))
          rs
  done;

  (* 2. Construire la matrice augmentée [A | bx | by] *)
  let n = Hashtbl.length var_id in
  let m = List.length !rules_list in
  let mat = Array.make_matrix m (n + 2) 0.0 in

  let add_term row coeff var =
    match Hashtbl.find_opt known var with
    | Some (vx, vy) ->
        row.(n) <- row.(n) -. (coeff *. float_of_int vx);
        row.(n + 1) <- row.(n + 1) -. (coeff *. float_of_int vy)
    | None ->
        let j = Hashtbl.find var_id var in
        row.(j) <- row.(j) +. coeff
  in

  List.iteri
    (fun i r ->
      let row = mat.(i) in
      match r with
      | From (b, a, dx, dy) ->
          row.(n) <- float_of_int dx;
          row.(n + 1) <- float_of_int dy;
          add_term row 1.0 b;
          add_term row (-1.0) a
      | Between (b, a, c) ->
          add_term row 2.0 b;
          add_term row (-1.0) a;
          add_term row (-1.0) c)
    !rules_list;

  (* 3. Pivot de Gauss-Jordan avec pivot partiel *)
  let pivot_row = ref 0 in
  for col = 0 to n - 1 do
    if !pivot_row < m then (
      let best = ref !pivot_row in
      for i = !pivot_row + 1 to m - 1 do
        if abs_float mat.(i).(col) > abs_float mat.(!best).(col) then best := i
      done;
      if abs_float mat.(!best).(col) > 1e-9 then (
        let tmp = mat.(!pivot_row) in
        mat.(!pivot_row) <- mat.(!best);
        mat.(!best) <- tmp;
        let piv = mat.(!pivot_row).(col) in
        for j = col to n + 1 do
          mat.(!pivot_row).(j) <- mat.(!pivot_row).(j) /. piv
        done;
        for i = 0 to m - 1 do
          if i <> !pivot_row && abs_float mat.(i).(col) > 1e-12 then
            let f = mat.(i).(col) in
            for j = col to n + 1 do
              mat.(i).(j) <- mat.(i).(j) -. (f *. mat.(!pivot_row).(j))
            done
        done;
        incr pivot_row))
  done;

  (* 4. Lire la solution pour look_for (indice 0) *)
  let target_col = Hashtbl.find var_id look_for in
  let x = int_of_float (Float.round mat.(target_col).(n)) in
  let y = int_of_float (Float.round mat.(target_col).(n + 1)) in
  (x, y)

exception FOUND

let exec_instruction2 look_for instructions known =
  let queue = Queue.create () in
  Hashtbl.iter (fun key _ -> Queue.push key queue) known;

  let add_known loc pos =
    Hashtbl.add known loc pos;
    Queue.push loc queue
  in

  try
    while not (Queue.is_empty queue) do
      if Hashtbl.mem known look_for then raise FOUND
      else
        let v = Queue.pop queue in
        let rules_v = Hashtbl.find_opt instructions v in
        match rules_v with
        | Some x ->
            List.iter
              (function
                | From (b, a, dx, dy) -> (
                    match
                      (Hashtbl.find_opt known b, Hashtbl.find_opt known a)
                    with
                    | Some (xb, yb), None -> add_known a (xb - dx, yb - dy)
                    | None, Some (xa, ya) -> add_known b (xa + dx, ya + dy)
                    | _ -> ())
                | Between (b, a, c) -> (
                    match
                      ( Hashtbl.find_opt known b,
                        Hashtbl.find_opt known a,
                        Hashtbl.find_opt known c )
                    with
                    | Some (xb, yb), Some (xa, ya), None ->
                        add_known c ((2 * xb) - xa, (2 * yb) - ya)
                    | Some (xb, yb), None, Some (xc, yc) ->
                        add_known a ((2 * xb) - xc, (2 * yb) - yc)
                    | None, Some (xa, ya), Some (xc, yc) ->
                        add_known b ((xa + xc) / 2, (ya + yc) / 2)
                    | _ -> ()))
              x
        | None -> ()
    done;
    let print_rule = function
      | From (b, a, dx, dy) ->
          Printf.printf "From: %s(%b) = %s(%b) + (%d,%d)\n" b
            (Hashtbl.mem known b) a (Hashtbl.mem known a) dx dy
      | Between (b, a, c) ->
          Printf.printf "Between: %s(%b) between %s(%b) and %s(%b)\n" b
            (Hashtbl.mem known b) a (Hashtbl.mem known a) c
            (Hashtbl.mem known c)
    in
    Option.iter (List.iter print_rule) (Hashtbl.find_opt instructions look_for);
    solve_linear_component look_for instructions known
  with FOUND -> Hashtbl.find known look_for

let find_x file look_for =
  let instructions, known = parse_file2 file in
  exec_instruction2 look_for instructions known
