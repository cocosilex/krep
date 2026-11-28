open Regex

type nfa = {
  state_c : int ;
  letters_c : int ;
  initials : int list ;
  finals : bool array ;
  delta : int list array array
}

val of_lin_regex : lin_regex -> int -> nfa
val decode : nfa -> char array -> nfa 
val glushkov : regex -> int -> nfa
