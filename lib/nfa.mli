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
val bit_delta_hat_star : bit_nfa -> char list -> bool
val build_fast_automata : regex -> int -> bit_nfa
