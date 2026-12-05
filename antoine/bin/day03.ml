open Aoc.Day03

let main () =
  let arr = arr_from_file "inputs/day03.txt" in

  let squares = compute_squares arr in
  Format.printf "%d\n" squares;

  let list = arr_from_file "inputs/day03.txt" in
  let squares2 = compute_squares_rotated list in

  Format.printf "%d\n" squares2

let () = main ()
