let rec append x lst =
  match lst with
  | [] -> x
  | h::t -> h::(append x t) ;;


let rec shiftL n xs = 
  if n = 0 then xs
  else match xs with
    | [] -> []
    | h::t -> shiftL (n-1) (append [h] t);;

