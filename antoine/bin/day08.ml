open Aoc.Day08

let main () =
  let p = get_password "inputs/day08.txt" in
  Format.printf "%s\n" p;

  get_password2 "inputs/day08.txt" 100000000000000

let () = main ()
