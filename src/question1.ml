(** Question 1 **)
let rec append xs ys =
match xs with 
|[] -> ys (* The second list should be returned if the first list is empty*)
|x::xs -> x :: append xs ys;;(* Otherwise, prepend the head of the first list to the result of appending the rest *)

(* Function to perform a left shift on a list by a given number of positions *)
(* shiftL : int -> 'a list -> 'a list *)

(* a *)
(* shiftL : int -> 'a list -> 'a list *)
let rec shiftL n zs =
    match zs with 
    |[] -> [](* If the list is empty, return an empty list *)
    |z::zs ->
    if n = 0 then z :: zs (* If no shifts are needed, return the list as is *)
    else shiftL (n - 1) (append zs [z] );;(* If no shifts are needed, return the list as is *)

(* shiftR : int -> 'a list -> 'a list *)
let rec length xs =
    match xs with
    | [] -> 0(* If the list is empty, return 0 *)
    | _ :: xs -> 1 + length xs;;(* Otherwise, count the head and recurse on the tail *)

    (* Function to perform a right shift on a list by a given number of positions *)
    let shiftR n xs =
    let len = length xs in(* Compute the length of the list *)
    if len = 0 then  xs (* If the list is empty, return it as is *)
    else shiftL (len - (n mod len)) xs;;(* Otherwise, perform the left shift equivalent to the right shift *)
  


(* b *)
(* isShiftedL : 'a list -> 'a list -> bool * int *)
let rec isShiftedL xs ys =
    (* Auxiliary recursive function to check shifts up to the length of the list *)
    let rec aux xs ys n =
      if n > length xs then (false, -1)(* If we've checked all possible shifts, return false *)
      else if shiftL n xs = ys then (true, n)(* If the shifted list matches, return true and the shift amount *)
      else aux xs ys (n + 1)(* Otherwise, increment the shift and continue *)
    in
    aux xs ys 0;;(* Start the auxiliary function with an initial shift of 0 *)

  

