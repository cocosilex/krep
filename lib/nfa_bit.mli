open Regex

type bit_nfa = {
    state_c : int;
    letters_c : int;
    initials : int;
    finals : int;
    delta : int array array;
  }

val bit_of_lin_regex : lin_regex -> int -> bit_nfa
val bit_decode : bit_nfa -> g_char array -> bit_nfa
val bit_glushkov : regex -> int -> bit_nfa

exception Final

val bit_delta_hat_star : bit_nfa -> char list -> bool
val build_fast_automata : regex -> int -> bit_nfa
