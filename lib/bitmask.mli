type bitmask = int array

exception Bitmask_Bad_Usage

val bzero : int -> bitmask
val breset : bitmask -> unit
val bor : bitmask -> bitmask -> bitmask
val band : bitmask -> bitmask -> bitmask
val b_is_zero : bitmask -> bool
val b_is_non_empty_intersection : bitmask -> bitmask -> bool
val b_is_active : int -> bitmask -> bool
val b_of_index : int -> int -> bitmask
