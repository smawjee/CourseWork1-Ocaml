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

let rec length xs =
  match xs with
  | [] -> 0
  | _ :: xs -> 1 + length xs;;

). let rec validPict (p: pict) : bool =
  match p with
  | [] -> true  (* An empty picture is valid *)
  | x :: ys ->  (* Use x for the first row and ys for the rest *)
      let row_len = length x in (* Get the length of the first row *)
      (* Define a recursive function to check that all rows have the same length *)
      let rec check_length rows =
        match rows with
        | [] -> true (* No more rows to check, so they're all valid *)
        | y :: ys' -> length y = row_len && check_length ys' (* Check the current row and recurse *)
      in
      check_length ys
;;


(* validNondesc : nondesc -> bool *)
(* Check if a nonogram description matches the dimensions of the picture *)
  let validNondesc (desc: nondesc) (p: pict) : bool =
    (* Destructure the nonogram description into row and column descriptions *)
    let (row_descs, col_descs) = desc in
    
    (* Calculate the number of rows in the picture *)
    let num_rows = length p in
    
    (* Calculate the number of columns in the picture *)
    let num_cols =
      match p with
      | [] -> 0  (* If the picture is empty, there are 0 columns *)
      | xs :: ys -> length xs  (* Use xs for the first row and ys for the rest *)
    in
    
    (* Check if the number of row descriptions matches the number of rows,
       and the number of column descriptions matches the number of columns *)
    length row_descs = num_rows && length col_descs = num_cols
  



(* b (4 marks) *)

(* Helper function to match a row or column with its description *)
let rec match_desc ds rs =
  match ds, rs with
  | [], [] -> true  (* Both description and row are empty, they match *)
  | [], false :: rs' -> match_desc [] rs'  (* No more filled blocks, rest must be empty *)
  | [], true :: _ -> false  (* More filled blocks, but no more in description *)
  | n :: ds', _ ->
      (* Helper function to consume a block of true values *)
      let rec consume_trues cnt rs =
        match rs with
        | [] -> if cnt = 0 then [] else failwith "Not enough trues"
        | true :: rs' -> if cnt > 0 then consume_trues (cnt - 1) rs' else rs
        | false :: rs' -> if cnt = 0 then rs else failwith "Unexpected false in a block of true"
      in
      let rest_rs = consume_trues n rs in
      match rest_rs with
      | [] -> match_desc ds' []  (* Move to the next segment of the description *)
      | false :: rs' -> match_desc ds' rs'  (* Move to the next block after encountering a false *)
      | true :: _ -> false  (* There should not be more trues, should start a new block *)

      (* Extract a column from the picture *)
      (* Extract a column from the picture *)
let rec extract_col pic idx =
  match pic with
  | [] -> []  (* No more rows, return an empty list *)
  | row :: pic' ->
      (* Helper function to get the ith element from a row *)
      let rec get_col row idx =
        match row with
        | [] -> failwith "Index out of bounds"
        | y :: ys -> if idx = 0 then y else get_col ys (idx - 1)
      in
      let col_elem = get_col row idx in
      col_elem :: extract_col pic' idx  (* Add the element to the result and recurse *)

      (* Main function to check if the picture matches the nonogram description *)
        (* Main function to check if the picture matches the nonogram description *)
let rec checkPict (rds, cds : nondesc) (p : pict) =
  (* Check all rows against row descriptions *)
  let rec check_rows rds p =
    match rds, p with
    | [], [] -> true  (* All rows checked *)
    | d :: rds', row :: p' -> if match_desc d row then check_rows rds' p' else false
    | _ -> false  (* Length mismatch between description and rows *)
  in
  (* Check all columns against column descriptions *)
  let rec check_cols cds idx =
    match cds with
    | [] -> true  (* All columns checked *)
    | d :: cds' ->
        let col = extract_col p idx in
        if match_desc d col then check_cols cds' (idx + 1) else false
  in
  (* First check rows, then columns *)
  check_rows rds p && check_cols cds 0

(* c (5 marks) *)

(* nonSols1d : rdesc -> int -> bool list list *)
let rec rev xs acc =
  match xs with
  | [] -> acc
  | x :: xs -> rev xs (x :: acc)

let reverse xs = rev xs [] ;;

(* Function to check if a row matches its description *)
  let rec match_desc d r =
    (* Helper function to consume a block of true values *)
    let rec consume_trues cnt r =
      match r with
      | [] -> if cnt == 0 then [] else failwith "Not enough trues"
      | true :: rs -> if cnt > 0 then consume_trues (cnt - 1) rs else r
      | false :: rs -> if cnt == 0 then r else failwith "Unexpected false in a block of true"
    in
    (* Reverse both description and row for easier matching *)
    match reverse d, reverse r with
    | [], [] -> true  (* Both description and row are empty, they match *)
    | [], false :: rs -> match_desc [] rs  (* No more filled blocks, rest must be empty *)
    | [], true :: _ -> false  (* More filled blocks, but no more in description *)
    | n :: ds, _ ->
        let rest_rs = consume_trues n r in
        match rest_rs with
        | [] -> match_desc ds []  (* Move to the next segment of the description *)
        | false :: rs -> match_desc ds rs  (* Move to the next block after encountering a false *)
        | true :: _ -> false  (* There should not be more trues, should start a new block *)
  
      let rec make_row n =
        if n = 0 then [] else false :: make_row (n - 1)

      (* Function to replace the nth element in a row with a given value *)
let rec replace row n x = 
  match row with
  | [] -> []
  | hd :: tl -> if n == 0 then x :: tl else hd :: replace tl (n - 1) x

      
      let rec place_blocks d row idx acc =
        match d with
        | [] -> row :: acc
        | b :: bs -> 
            let rec place_block i acc =
              if i + b > length row then acc
              else 
                let new_row = replace row i true in
                let acc = place_blocks bs new_row (i + b + 1) acc in
                place_block (i + 1) acc
            in
            place_block idx acc

            (* Main function to generate all possible solutions for a one-dimensional nonogram *)
let nonSols1d (d : rdesc) (n : int) : bool list list =
  let row = make_row n in  (* Create a row with n false values *)
  place_blocks d row 0 []  (* Start placing blocks from the beginning *)
