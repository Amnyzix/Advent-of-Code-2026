open Aoc.Day05

let main () =
  let x = get_combinations "inputs/day05.txt" in
  Format.printf "\n%d\n" x;

  let x = get_combinations2 "inputs/day05.txt" in
  Format.printf "\n%d\n" x

let () = main ()
