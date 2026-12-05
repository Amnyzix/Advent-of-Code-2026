exception Not_Match

let match_pattern pattern c =
  (* use i mod pattern.length remove the ref but it's
  less optimal i think because of the overhead of the modulo operation *)
  let buf = Bytes.of_string pattern in
  let cpt = ref 0 in
  try
    for i = 0 to String.length c - 1 do
      if !cpt >= String.length pattern then cpt := 0;

      if c.[i] = '?' || c.[i] = Bytes.get buf !cpt then cpt := !cpt + 1
      else
        begin if Bytes.get buf !cpt = '?' then begin
          Bytes.set buf !cpt c.[i];
          cpt := !cpt + 1
        end
        else raise Not_Match
        end
    done;
    true
  with Not_Match -> false

let find_pattern c =
  let pattern = ref (String.make 1 c.[0]) in
  let cpt = ref 1 in
  while not (match_pattern !pattern c) do
    pattern := !pattern ^ String.make 1 c.[!cpt];
    cpt := !cpt + 1
  done;
  String.length !pattern

let list_from_file file = In_channel.with_open_text file In_channel.input_lines

let total_instructions file =
  let rec aux l = match l with t :: q -> find_pattern t + aux q | [] -> 0 in
  aux (list_from_file file)

(*Part 2*)
let read_input file =
  let s = In_channel.with_open_text file In_channel.input_all in
  s |> String.to_seq |> Seq.filter (fun c -> c <> '\n') |> String.of_seq

let total_instructions2 file =
  let s = read_input file in
  find_pattern s
