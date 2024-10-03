let rec append x lst =
  match lst with
  | [] -> [x]
  | h::t -> h::(append x t) ;;

let rec size acc lst =
  match lst with
    | [] -> failwith "Empty list"
    | [x] -> x
    | h::t -> size (acc+1) t;;


let rec shiftL n xs = 
  if n = 0 then xs
  else match xs with
    | [] -> []
    | h::t -> shiftL (n-1) (append h t);;

let shiftR n xs = 
  let size = size 0 xs in
    let nLeft = size - n in
      shiftL nLeft xs;;