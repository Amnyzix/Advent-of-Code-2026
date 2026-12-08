let parse_file file =
  let l = In_channel.with_open_text file In_channel.input_lines in
  match l with
  | [ t1; t2; t3 ] ->
      ( t1 |> String.split_on_char ':' |> List.tl |> List.hd |> String.trim,
        t2 |> String.split_on_char ':' |> List.tl |> List.hd |> String.trim
        |> int_of_string,
        t3 |> String.split_on_char ':' |> List.tl |> List.hd |> String.trim
        |> int_of_string )
  | _ -> failwith "Invalid input format"

let reverse_string s =
  let buf = Buffer.create (String.length s) in
  for i = String.length s - 1 downto 0 do
    Buffer.add_char buf s.[i]
  done;
  buf

let get_password file =
  let seed, start, length = parse_file file in

  (*approximative estimation of size needed for the final string (after all the steps)*)
  let buf = Buffer.create (start + length + String.length seed) in

  Buffer.add_string buf seed;

  let rec step n =
    if Buffer.length buf >= start + length then
      Buffer.sub buf (start - 1) length
    else begin
      let new_string = Buffer.sub buf n (n + 1) in
      Buffer.add_buffer buf (reverse_string new_string);
      step (n + 1)
    end
  in

  step 0

(*Part 2*)
let find_step d =
  (* Plus petit N tel que N * (N + 1) / 2 >= d *)
  let n =
    int_of_float (ceil ((-1. +. sqrt (1. +. (8. *. float_of_int d))) /. 2.))
  in
  let rec adjust k =
    if (k - 1) * k / 2 >= d then adjust (k - 1)
    else if k * (k + 1) / 2 < d then adjust (k + 1)
    else k
  in
  adjust n

let rec char_at seed x =
  let l0 = String.length seed in
  if x <= l0 then seed.[x - 1]
  else
    let n = find_step (x - l0) in
    let l_n = l0 + (n * (n + 1) / 2) in
    char_at seed (l_n + n - x)

let get_password2 file offset =
  (*offset = 100000000000000*)
  let seed, start, length = parse_file file in

  for i = 0 to length - 1 do
    let c = char_at seed (start + i + offset) in
    Format.printf "%c" c
  done;
  Format.printf "\n"
