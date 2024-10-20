(** CW2, QUESTION 2 **)

(* a (3 marks) *)

(* Provide definitions below! Remember to include comments to justify your solutions. *)

type suit = Clubs | Diamonds | Hearts | Spades
type card = { suit: suit; rank: card_rank }
and card_rank = Two | Three | Four | Five | Six | Seven | Eight | Nine | Ten | Jack | Queen | King | Ace
;;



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
    { suit = card_suit; rank = card_rank }
;;
(* c (4 marks) *)

(* winner : suit option -> card list -> int *)
let winner = failwith "Not implemented";;
