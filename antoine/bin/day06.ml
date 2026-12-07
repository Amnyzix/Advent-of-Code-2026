open Aoc.Day06

let main () =
  (*show_graph (construct_graph "inputs/day06.txt");*)
  let result = four_src_convergent_bfs "inputs/day06.txt" in
  Format.printf "\n%s\n" result;

  let result = four_src_convergent_bfs "inputs/test.txt" in
  Format.printf "\n%s\n" result;

  let x, y =
    pos "inputs/day06.txt" "2026" ("1", 47, 30) ("2", 29, 59) ("3", 56, 35)
  in
  Format.printf "\n(%d, %d)\n" x y

let () = main ()
