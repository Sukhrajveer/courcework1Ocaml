(** CW2, QUESTION 2 **)

(* a (3 marks) *)

(* Provide definitions below! Remember to include comments to justify your solutions. *)
type suit = Clubs | Diamonds | Hearts | Spades



type card_rank =
    Two
  | Three
  | Four
  | Five
  | Six
  | Seven
  | Eight
  | Nine
  | Ten
  | Jack
  | Queen
  | King
  | Ace

  type card = {suit: suit; rank: card_rank}


(* validSuit : suit -> bool *)

let validSuit (s: suit) : bool =
  match s with
  | Clubs | Diamonds | Hearts | Spades -> true;;


(* validCard : card -> bool *)

let validCard (c: card) : bool = 
  validSuit c.suit;;

(* b (3 marks) *)


(* parseSuit : string -> suit *)
let parseSuit s
= match s with
| "C" -> Clubs
| "D" -> Diamonds
| "H" -> Hearts
| "S" -> Spades
| _ -> failwith "Invalid Suit";;


(* parseCard : string -> card *)
let parseCard s =
  if String.length s <> 2 then failwith "Invalid card format"
  else
  let value_char = String.get s 0 in
  let suit_char = String.get s 1 in
  let card_rank = match value_char with
    | '2' -> Two
    | '3' -> Three
    | '4' -> Four
    | '5' -> Five
    | '6' -> Six
    | '7' -> Seven
    | '8' -> Eight
    | '9' -> Nine
    | 'T' | 't' -> Ten
    | 'J' | 'j' -> Jack
    | 'Q' | 'q' -> Queen
    | 'K' | 'k' -> King
    | 'A' | 'a' -> Ace
    | _ -> failwith "Invalid card value"
  in
  let card_suit = parseSuit (String.make 1 suit_char) in
  { suit = card_suit; rank = card_rank}
;;


(* c (4 marks) *)


(* winner : suit option -> card list -> int *)
let rank_val (r, _) =
  match r with
  | Two -> 2 | Three -> 3 | Four -> 4 | Five -> 5 | Six -> 6
  | Seven -> 7 | Eight -> 8 | Nine -> 9 | Ten -> 10
  | Jack -> 11 | Queen -> 12 | King -> 13 | Ace -> 14

  (* Determine if the first card is better than the second, considering the trump suit *)
let better x trump (r1, s1) (r2, s2) =
  match x with
 | Some t when s1 = t && s2 <> t -> true  (* First card is a trump suit, second is not *)
  | Some t when s2 = t && s1 <> t -> false  (* Second card is a trump suit, first is not *)
  | _ -> rank_val r1 > rank_val r2  (* Compare by rank values if both cards are of the same suit *)

  
 (* Find the best card in the list *)
let rec bst x trump = function
| [] -> failwith "Empty list"  (* Should not happen, as the list is expected to contain cards *)
| [y] -> y  (* If only one card, it is the best by default *)
| y :: ys ->
    let b = bst trump ys in  (* Recursively find the best card in the rest of the list *)
    if better x trump y b then y else b  (* Compare the current card with the best card found so far *)

  (* Recursively find the index of the best card in the list *)
let rec idx best xs i =
  match xs with
  | [] -> 0  (* Should not happen if the best card is in the list *)
  | x :: rest ->
      if x = best then i  (* If the current card is the best, return the current index *)
      else idx best rest (i + 1)  (* Otherwise, continue searching in the rest of the list, incrementing the index *)

  (* Main function to determine the winner based on the best card *)
let winner x xs =
  let trump = match xs with
  |(rank, suit) :: _ -> suit 
  |[] -> failwith "The list is Empty"
in
  let best = bst trump xs in  (* Find the best card in the given list of cards *)
  idx best xs 0  (* Find and return the index of the best card *)