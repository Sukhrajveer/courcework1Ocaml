(** Question 1 **)
let rec append xs ys =
match xs with 
|[] -> ys 
|x::xs -> x :: append xs ys;;

(* a *)
(* shiftL : int -> 'a list -> 'a list *)
let rec shiftL n zs =
    match zs with 
    |[] -> []
    |z::zs ->
    if n = 0 then z :: zs 
    else shiftL (n - 1) (append zs [z] );;

(* shiftR : int -> 'a list -> 'a list *)
let rec length xs =
    match xs with
    | [] -> 0
    | _ :: xs -> 1 + length xs;;

    Let shiftR n xs =
    let len = length xs in
    if len = 0 then  xslet 
    else shiftL (len - (n mod len)) xs;;
  


(* b *)
(* isShiftedL : 'a list -> 'a list -> bool * int *)
let rec isShiftedL xs ys =
    let rec aux xs ys n =
      if n > length xs then (false, -1)
      else if shiftL n xs = ys then (true, n)
      else aux xs ys (n + 1)
    in
    aux xs ys 0;;
  

