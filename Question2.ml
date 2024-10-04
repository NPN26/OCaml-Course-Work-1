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