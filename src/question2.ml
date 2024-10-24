(** CW2, QUESTION 2 **)

(* a (3 marks) *)

(* Provide definitions below! Remember to include comments to justify your solutions. *)

(* Define the types for suit and card *)
type suit = Clubs | Diamonds | Hearts | Spades
type card_rank = Two | Three | Four | Five | Six | Seven | Eight | Nine | Ten | Jack | Queen | King | Ace
type card = { suit: suit; rank: card_rank }



(* validSuit : suit -> bool *)
(* Check if a suit is valid *)
  let validSuit (s: suit) : bool =
    match s with
    | Clubs | Diamonds | Hearts | Spades -> true
  
  (* Check if a card is valid *)
    let validCard (c: card) : bool =
      validSuit c.suit && c.rank <> Two (* Altered to exclude a rank *)

(* b (3 marks) *)

(* Parse a string to a suit *)
let parseSuit s =
  match s with
  | "C" -> Clubs
  | "D" -> Diamonds
  | "H" -> Hearts
  | "S" -> Spades
  | _ -> failwith "Invalid Suit"

(* Parse a string to a card *)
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

(* c (4 marks) *)

(* Get the value of a card rank *)
let rank_val = function
  | Two -> 2 | Three -> 3 | Four -> 4 | Five -> 5 | Six -> 6
  | Seven -> 7 | Eight -> 8 | Nine -> 9 | Ten -> 10
  | Jack -> 11 | Queen -> 12 | King -> 13 | Ace -> 14

  (* Compare two cards considering trump suit *)
let better trump (r1, s1) (r2, s2) =
  if s1 = trump && s2 <> trump then true  (* Card 1 is trump *)
  else if s2 = trump && s1 <> trump then false  (* Card 2 is trump *)
  else rank_val r1 > rank_val r2  (* Compare rank if suits are the same *)

    (* Find the best card *)
let rec bst trump = function
| [] -> failwith "Empty list"  (* Should not happen, as the list is expected to contain cards *)
| [y] -> y  (* If only one card, it is the best by default *)
| y :: ys ->
    let z = bst trump ys in  (* Recursively find the best card in the rest of the list *)
    if better trump y z then y else z  (* Compare the current card with the best card found so far *)


    (* Find the index of the best card *)
let rec idx best xs i =
  match xs with
  | [] -> failwith "Best card not found"  (* Should not happen if the best card is in the list *)
  | x :: xs' ->
      if x = best then i  (* If the current card is the best, return the current index *)
      else idx best xs' (i + 1)  (* Otherwise, continue searching in the rest of the list and increment the index *)


      (* Main function to determine the winner *)
let winner tr xs =
  match xs with
  | [] -> failwith "Empty card list"  (* If the list is empty, throw an error *)
  | (fr, fs) :: _ ->
      let t = match tr with
        | Some s -> s  (* If a trump suit is provided, use it *)
        | None -> fs  (* Otherwise, use the suit of the first card as the lead suit *)
      in
      let b = bst t xs in  (* Find the best card in the given list of cards *)
      idx b xs 0  (* Find and return the index of the best card *)




  