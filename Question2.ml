type suit = Heart | Diamond | Club | Spade;;
type card = Two | Three | Four | Five | Six | Seven | Eight | Nine | Ten | Jack | Queen | King | Ace;;

let validSuit suit = 
  match suit with
  | "H" -> true
  | "D" -> true
  | "C" -> true
  | "S" -> true
  | _ -> false;;

let validCard card =
  match card with
  | "2" -> true
  | "3" -> true
  | "4" -> true
  | "5" -> true
  | "6" -> true
  | "7" -> true
  | "8" -> true
  | "9" -> true
  | "10" -> true
  | "J" -> true
  | "Q" -> true
  | "K" -> true
  | "A" -> true
  | _ -> false;;

let parseSuit suit =
  match suit with
  | "H" -> Heart
  | "D" -> Diamond
  | "C" -> Club
  | "S" -> Spade
  | _ -> failwith "Invalid suit";;

let parseCard card =
  match card with
  | "2" -> Two
  | "3" -> Three
  | "4" -> Four
  | "5" -> Five
  | "6" -> Six
  | "7" -> Seven
  | "8" -> Eight
  | "9" -> Nine
  | "T" -> Ten
  | "J" -> Jack
  | "Q" -> Queen
  | "K" -> King
  | "A" -> Ace
  | _ -> failwith "Invalid card";;