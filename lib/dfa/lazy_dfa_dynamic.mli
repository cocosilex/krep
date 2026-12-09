open Nfa_bit_dynamic

type bit_dynamic_cache = {
    size : int;
    tbl : (int array * char, int array) Hashtbl.t;
  }

val bdynamic_cache_create : int -> bit_dynamic_cache

val bit_dynamic_delta_hat_star_lazy :
  int -> bit_dynamic_nfa -> bit_dynamic_cache -> string -> bool
