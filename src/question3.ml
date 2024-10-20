(** CW1, QUESTION 3 **)

(* The type of (black-and-white) pictures *)
type pict = bool list list 

(* The type of descriptions of rows *)
type rdesc = int list

(* The type of complete (2D) nonogram descriptions *)
type nondesc = rdesc list * rdesc list

(* Remember to explain your solutions in comments below! *)

(* a (3 marks) *)

(* validPict : pict -> bool *)
). let rec validPict (p: pict) : bool =
  match p with
  | [] -> true  (* An empty picture is valid *)
  | x :: ys ->  (* Use x for the first row and ys for the rest *)
      let row_len = length x in
      let rec check_length rows =
        match rows with
        | [] -> true
        | y :: ys' -> length y = row_len && check_length ys'
      in
      check_length ys
;;


(* validNondesc : nondesc -> bool *)
let validNondesc (desc: nondesc) (p: pict) : bool =
  let (row_descs, col_descs) = desc in
  let num_rows = length p in
  let num_cols =
    match p with
    | [] -> 0
    | x :: ys -> length x  (* Use x for the first row and ys for the rest *)
  in
  length row_descs = num_rows && length col_descs = num_cols;;



(* b (4 marks) *)

(* checkPict : nondesc -> pict -> bool *)
let checkPict = failwith "Not implemented"

(* c (5 marks) *)

(* nonSols1d : rdesc -> int -> bool list list *)
let nonSols1d = failwith "Not implemented"
