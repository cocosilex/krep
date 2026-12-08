open Regex

type bit_64_nfa = {
    state_c : int;
    letters_c : int;
    initials : int; (* bitmask *)
    finals : int; (* bitmask *)
    delta : int array array; (* delta.(state).(char) = dst_bitmask *)
  }

exception Final

val bit_64_glushkov : regex -> int -> bit_64_nfa
val bit_64_delta_hat_star : bit_64_nfa -> string -> bool
