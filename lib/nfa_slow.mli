open Regex

type nfa = {
    state_c : int;
    letters_c : int;
    initials : int list;
    finals : bool array;
    delta : int list array array;
  }

val of_lin_regex : lin_regex -> int -> nfa
val decode : nfa -> g_char array -> nfa
val glushkov : regex -> int -> nfa

exception Final

val delta_hat_star : nfa -> char list -> bool
