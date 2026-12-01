module MakeHeap(Ord : sig type t val compare : t-> t -> int end) = struct
  type t = {
    mutable data : Ord.t array;
    mutable size : int;
  }

  let create d = { data = Array.make 8 d; size = 0 }   

  let create_with_capacity d n =
    let n = max 8 n in (*safe_guard : minimum capacity to avoid errors in ensure_capacity*)
    { data = Array.make n d; size = 0 }   

  let is_empty h = h.size = 0

  let parent i = (i - 1)/2 (* integer division *)
  let left i = 2 * i + 1
  let right i = 2 * i + 2

  let swap h i j = 
    let temp = h.data.(i) in
    h.data.(i) <- h.data.(j);
    h.data.(j) <- temp

  let sift_up h i =
    let rec aux i =
      if i > 0 && Ord.compare h.data.(parent i) h.data.(i) < 0 then
        begin
          swap h i (parent i);
          aux (parent i)
        end
    in
    aux i

  let sift_down h i =
    let rec aux i =
      let left = left i in
      let right = right i in

      let m =
        if left < h.size && Ord.compare h.data.(left) h.data.(i) > 0 
          then left else i
      in
          
      let m =
        if right < h.size && Ord.compare h.data.(right) h.data.(m) > 0
        then right else m
      in
          
      if m <> i then begin
        swap h i m;
        aux m
      end else ()
    in 
    aux i


  let ensure_capacity h x =
    if Array.length h.data = h.size
    then begin
      let new_cap = max 8 (h.size * 2) in (*avoid new array with size 0 if h.size = 0*)
      let h2 = Array.make new_cap x in
      (*copy h.size elements of h.data from index 0 in to h2 from index 0*)
      Array.blit h.data 0 h2 0 h.size;
      h.data <- h2;
    end
  
  let push h x = 
    ensure_capacity h x;
    h.data.(h.size) <- x;
    h.size <- h.size + 1;
    sift_up h (h.size -1)
  
  let pop h =
    if is_empty h then failwith "empty heap" else
    let max = h.data.(0) in
    h.data.(0) <- h.data.(h.size-1);
    h.size <- h.size - 1;
    sift_down h 0;
    max
  
  let peek h = 
    if is_empty h then failwith "empty heap" else h.data.(0)
  
  let size h = h.size

  let of_array arr =
    let n = Array.length arr in
    let h = { data = Array.copy arr; size = n } in
    if n >= 2 then
      for i = (n - 2) / 2 downto 0 do
        sift_down h i
      done;
    h   

end

module TupleMaxOrd = struct
  type t = int * int
  let compare (_, a) (_, b) = compare a b
end

module IntTupleMaxHeap = MakeHeap(TupleMaxOrd)   

module TupleMinOrd = struct
  type t = int * int
  let compare (_, a) (_, b) = Int.compare b a
end

module IntTupleMinHeap = MakeHeap(TupleMinOrd)
