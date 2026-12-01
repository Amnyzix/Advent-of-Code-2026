open Format
open Hashtbl
open Aoc
module MaxHeap = Heap.IntTupleMaxHeap
module MinHeap = Heap.IntTupleMinHeap

let getOccurencies l =
  let occurencies = create 6 in
  let rec aux l = match l with
    | t::q -> if mem occurencies t
              then replace occurencies t ((find occurencies t) + 1)
              else add occurencies t 1;
              aux q
    | [] -> ();
  in
  aux l;
  occurencies;;


let readInput file =
  (*l is in reverse order of the file*)
	let ic = open_in file in
	let l = ref [] in
		
	let rec read () =
		let s = input_line ic in
		l := [int_of_string s] @ !l;
		read() ;
	in

	try
		read() ;
	with End_of_file -> close_in ic; (!l) ;;


let main ()=
	let l = readInput "inputs/day01.txt" in

  let occurencies = getOccurencies l in

  let arr = Array.of_seq (Hashtbl.to_seq occurencies) in

  (*First part*)
  let heap = MaxHeap.of_array arr in

  let (k1,_) = MaxHeap.pop heap in 
  let (k2,_) = MaxHeap.pop heap in 
  let (k3,_) = MaxHeap.pop heap in 
  printf "%d\n" (k1*k2*k3);

  (*Second part*)
  let heap = MinHeap.of_array arr in

  let (k1,_) = MinHeap.pop heap in 
  let (k2,_) = MinHeap.pop heap in 
  let (k3,_) = MinHeap.pop heap in 
  printf "%d\n" (k1*k2*k3);
;;

let () = main();;