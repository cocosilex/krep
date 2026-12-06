type regex =
    | Letter of char
    | Concat of regex * regex
    | Or of regex * regex
    | Star of regex
    | Any_letter
    | Epsilon
    | Empty

type g_char = G_Any_char | G_char of char

type lin_regex =
    | Letter_l of int
    | Concat_l of lin_regex * lin_regex
    | Or_l of lin_regex * lin_regex
    | Star_l of lin_regex
    | Epsilon_l
    | Empty_l

val linearise : regex -> int -> lin_regex * g_char array
val is_empty : lin_regex -> bool
val eps_in : lin_regex -> bool

module IntSet : Set.S with type elt = int
module PairSet : Set.S with type elt = int * int

val first_letters : lin_regex -> IntSet.t
val last_letters : lin_regex -> IntSet.t
val pair_factors : lin_regex -> PairSet.t

val firsts_lasts_pairs_fast :
  regex -> int -> g_char array * IntSet.t * IntSet.t * PairSet.t * bool
