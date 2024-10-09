type suit = Heart | Diamond | Club | Spade;;
type card = (suit*string);;

let validSuit suit = 
  match suit with
  | "H" -> true
  | "D" -> true
  | "C" -> true
  | "S" -> true
  | _ -> false;;

let validCard card =
  let suit = String.sub card 1 1 in
    if validSuit suit then
      let num = String.sub card 0 1 in
        if num = "A" || num = "2" || num = "3" || num = "4" || num = "5" || num = "6" || num = "7" || num = "8" || num = "9" || num = "T" || num = "J" || num = "Q" || num = "K" then
          true
        else
          false
    else
      false;;

let parseSuit suit =
  match suit with
  | "H" -> Heart
  | "D" -> Diamond
  | "C" -> Club
  | "S" -> Spade
  | _ -> failwith "Invalid suit";;

let parseCard card =
  if validCard card then
    let suit = String.sub card 1 1 in
      let num = String.sub card 0 1 in
      let suit = parseSuit suit in
        let num = 
          match num with
          | "A" -> 1
          | "2" -> 2
          | "3" -> 3
          | "4" -> 4
          | "5" -> 5
          | "6" -> 6
          | "7" -> 7
          | "8" -> 8
          | "9" -> 9
          | "T" -> 10
          | "J" -> 11
          | "Q" -> 12
          | "K" -> 13
          | _ -> failwith "Invalid number" in
          (suit,num)
  else
    failwith "Invalid card";;

(* suit option -> card list -> int *)
let winner trump cards =
  match cards with
  | [] -> failwith "No cards"
  | h::t -> parseCard h;;