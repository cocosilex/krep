type regex =
  | Letter of char
  | Concat of regex * regex
  | Or of regex * regex
  | Star of regex
  | Any_letter
  | Epsilon
  | Empty
  
type lin_regex =
  | Letter_l of int
  | Concat_l of lin_regex * lin_regex
  | Or_l of lin_regex * lin_regex
  | Star_l of lin_regex
  | Any_letter_l
  | Epsilon_l
  | Empty_l

exception Parsing_Error
val parse : string -> (regex * int)
val linearise : regex -> int -> (lin_regex * char array)

val is_empty : lin_regex -> bool
val eps_in : lin_regex -> bool

exception All_Letters
val first_letters : lin_regex -> int list
val last_letters : lin_regex -> int list
(* val l2_factors : lin_regex -> (int * int) list *)

