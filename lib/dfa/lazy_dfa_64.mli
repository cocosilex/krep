open Nfa_bit_64

type bit_64_cache = {
    seed : int;
    mask : int;
    mutable count : int;
    max_load : int;
    mutable states : int array;
    mutable codes : int array;
    mutable results : int array;
  }

val b64_cache_create : int -> bit_64_cache
val bit_64_delta_hat_star_lazy : bit_64_nfa -> bit_64_cache -> string -> bool
