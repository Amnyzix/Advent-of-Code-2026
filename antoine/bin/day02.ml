let read_input file =
  In_channel.with_open_text file input_line;;

let value_of c = match c with
  | 'r' -> 6
  | 'o' -> 5
  | 'y' -> 4
  | 'g' -> 3
  | 'b' -> 2
  | 'v' -> 1
  | _ -> failwith "Unknown color"
;;

(*Part 1*)
let robots s =
  let (result, _) = String.fold_left (
    fun (acc,current) c -> (
      if c = current
        then (acc + 6,c)
      else
        begin
        let new_acc = acc + ((6 - (value_of c - value_of current)) mod 6) in
        (new_acc, c)
        end)
    ) (0,'r') s
  in
  result
;;

(*Part 2*)
let robots2 s =
  let occurencies = Hashtbl.create 6 in
  
  String.iter (
    fun c -> (
      let count = Option.value (Hashtbl.find_opt occurencies c) ~default:0 in
      Hashtbl.replace occurencies c (count + 1)
    )
  ) s;

  let l = ['r';'v';'b';'g';'y';'o'] in
  
  let rec aux result acc l = match l with
    | t::q -> if Hashtbl.mem occurencies t 
              then aux (result + (Hashtbl.find occurencies t)*6 - acc) 1 q 
              else aux result (acc+1) q
    | [] -> result
  in
  aux 0 0 l;;

let main ()=
	let s = read_input "inputs/day02.txt" in

  let result = robots s in
  print_int result;
  print_newline();

  let result = robots2 s in
  print_int result;
  print_newline()
;;

let () = main();;