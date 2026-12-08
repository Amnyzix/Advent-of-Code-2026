open Aoc.Day07

let main () =
  let result = find_shovel "inputs/day07.txt" "SHOVEL" in
  Format.printf "\n(%d, %d)\n" (fst result) (snd result);

  let result = find_x "inputs/day07.txt" "X" in
  Format.printf "\n(%d, %d)\n" (fst result) (snd result)

let () = main ()
