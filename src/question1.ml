(** Question 1 **)
let rec concat xs ys =
match xs with 
|[] -> ys 
|x::xs -> x :: concat xs ys;;

(* a *)
(* shiftL : int -> 'a list -> 'a list *)
let rec shiftL n zs =
    match zs with 
    |[] -> failwith "Empty List"
    |z::zs ->
    if n = 0 then z :: zs 
    else shiftL (n - 1) (concat zs [z] );;

(* shiftR : int -> 'a list -> 'a list *)
utop  # let shiftR n xs =
    let len = length xs in
    if len = 0 then  failwith "Empty List"  (* Handle empty list case *)
    else shiftL (len - (n mod len)) xs;;
  


(* b *)
(* isShiftedL : 'a list -> 'a list -> bool * int *)
let rec isShiftedL xs ys =
    let rec aux xs ys n =
      if n > length xs then (false, -1)
      else if shiftL n xs = ys then (true, n)
      else aux xs ys (n + 1)
    in
    if length xs = 0 || length ys = 0 then failwith "Empty list"
    else aux xs ys 0;;
  

