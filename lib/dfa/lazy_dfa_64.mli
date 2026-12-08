open Nfa_bit_64

type bit_64_cache = {
  size : int;
  tbl : ((int * char), int) Hashtbl.t
}

val b64_cache_create : int -> bit_64_cache
val bit_64_delta_hat_star_lazy : bit_64_nfa -> bit_64_cache -> string -> bool
