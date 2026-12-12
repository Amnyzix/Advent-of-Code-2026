open Aoc.Day11

let main () =
  let ms = compute 2026 "inputs/day11.txt" in
  Format.printf "%d\n" ms;

  let ms = compute_invert2 2026 "inputs/day11.txt" in
  Format.printf "%d\n" ms

let () = main ()
