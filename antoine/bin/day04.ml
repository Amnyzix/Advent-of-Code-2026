open Aoc.Day04

let main () =
  let r = total_instructions "inputs/day04.txt" in
  Format.printf "%d\n" r;

  let r2 = total_instructions2 "inputs/day04.txt" in
  Format.printf "%d\n" r2

let () = main ()
