(** Question 1 **)

(* a *)
(* shiftL : int -> 'a list -> 'a list *)
  (* The shiftL function shifts a list to the left by n positions. *)
(* Base Case: If n is 0, the function returns the list as-is. *)
(* Recursive Case: If n is greater than 0, it recursively calls itself with n - 1 *)
(* The shiftL function shifts a list to the left by n positions. *)
(* and the list formed by moving the head element to the end using concat. *)

let rec shiftL n xs =
  match xs with
  | [] -> []  (* An empty list remains empty *)
  | x :: xs ->
      if n = 0 then x :: xs  (* If no shift is needed, return the list as is *)
      else shiftL (n - 1) (xs @ [x])  (* Move the first element to the end and reduce the shift count *)



(* shiftR : int -> 'a list -> 'a list *)
let rec length xs =
  match xs with
  | [] -> 0
  | _ :: xs -> 1 + length xs;;

  let shiftR n xs =
  if length xs = 0 then xs
  else shiftL (length xs - (n mod (length xs))) xs
;;


(* b *)
(* isShiftedL : 'a list -> 'a list -> bool * int *)
let rec isShiftedL  xs ys =
let rec aux xs ys n =
if n >  length xs then (false, -1)
else if shiftL n  xs = ys then (true , n)
else aux xs ys (n + 1) in aux xs ys 0;;




