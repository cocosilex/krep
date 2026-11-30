open Regex

type bitmask = int array

type bit_dynamic_nfa = {
    state_c : int;
    letters_c : int;
    initials : bitmask;
    finals : bitmask;
    delta : bitmask array array;
  }

exception Bitmask_Bad_Usage

val bit_dynamic_glushkov : regex -> int -> bit_dynamic_nfa
val bit_dynamic_delta_hat_star : int -> bit_dynamic_nfa -> string -> bool
