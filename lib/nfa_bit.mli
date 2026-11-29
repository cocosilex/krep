open Regex

type bitmask =
    | B64 of int
    | B128 of int * int
    | B256 of int * int * int * int
    | BDynamic of int array

type bit_nfa = {
    state_c : int;
    letters_c : int;
    initials : bitmask;
    finals : bitmask;
    delta : bitmask array array;
  }

exception Bitmask_Bad_Usage

val bzero : int -> bitmask
val bor : bitmask -> bitmask -> bitmask
val band : bitmask -> bitmask -> bitmask
val b_is_non_empty_intersection : bitmask -> bitmask -> bool
val b_is_active : int -> bitmask -> bool
val b_of_index : int -> int -> bitmask
val bit_of_lin_regex : lin_regex -> int -> bit_nfa
val bit_decode : bit_nfa -> g_char array -> int -> bit_nfa
val bit_glushkov : regex -> int -> bit_nfa

exception Final

val bit_delta_hat_star : int -> bit_nfa -> char list -> bool
val build_fast_automata : regex -> int -> bit_nfa
