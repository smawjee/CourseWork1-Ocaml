(** Question 1 **)

(* a *)
(* shiftL : int -> 'a list -> 'a list *)
let rec append xs ys =
  match xs with
  | [] -> ys
  | x :: xs  -> x :: append xs ys;;

  (* The shiftL function shifts a list to the left by n positions. *)
(* Base Case: If n is 0, the function returns the list as-is. *)
(* Recursive Case: If n is greater than 0, it recursively calls itself with n - 1 *)
(* The shiftL function shifts a list to the left by n positions. *)
(* and the list formed by moving the head element to the end using concat. *)



let rec shiftL n  xs =
match xs with
| [] -> []
| x :: xs  ->
if n = 0 then x :: xs
else shiftL (n - 1) ( append xs [x] );;



(* shiftR : int -> 'a list -> 'a list *)
let shiftR n xs =
  let len = length xs in
  if len = 0 then xs 
  else shiftL (len - (n mod len)) xs
;;



(* b *)
(* isShiftedL : 'a list -> 'a list -> bool * int *)
let rec isShiftedL  xs ys =
let rec aux xs ys n =
if n >  length xs then (false, -1)
else if shiftL n  xs = ys then (true , n)
else aux xs ys (n + 1) in aux xs ys 0;;




