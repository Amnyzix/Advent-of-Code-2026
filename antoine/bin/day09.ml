open Aoc.Day09

let main () =
  let ms = compute "inputs/test.txt" in
  Format.printf "%d\n" ms;

  let ms = compute "inputs/day09.txt" in
  Format.printf "%d\n" ms;

  let ms = compute2 "inputs/day09.txt" in
  Format.printf "%d\n" ms

let () = main ()
