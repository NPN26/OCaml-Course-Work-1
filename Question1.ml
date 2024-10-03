(* Function to append an element to the end of a list *)
let rec append x lst =
  match lst with
  | [] -> [x]
  | h::t -> h::(append x t) ;;

(* Function to get the size of a list *)
let rec size acc lst =
  match lst with
    | [] -> failwith "Empty list"
    | [x] -> x
    | h::t -> size (acc+1) t;;

(* Function to shift the elements of a list to the left by n *)
let rec shiftL n xs = 
  if n = 0 then xs
  else match xs with
    | [] -> []
    | h::t -> shiftL (n-1) (append h t);;

(* Function to shift the elements of a list to the right by n *)

let shiftR n xs = 
  let size = size 0 xs in
    let nLeft = size - n in
      shiftL nLeft xs;;
(* 
  Since I don't know how to remove only the last element in a list,
  I am using the size helper function to get the size and minus it from the n value given as a parameter,
  Because it will equal the same to shiftL if I minus it 
*)

(*
  I am using a helper function to check if the list is shifted to the left by n
*)
let rec isShiftedLHelper n xs ys =
  if n = size 0 xs then (false,-1)
  else if shiftL n xs = ys then (true,n)
  else isShiftedLHelper (n+1) xs ys;;

let isShiftedL xs ys = isShiftedLHelper 0 xs ys;;