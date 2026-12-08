type bitmask = int array

exception Bitmask_Bad_Usage

let bzero (n : int) : bitmask =
    let words = (n / 62) + 1 in
      Array.make words 0

let breset (b : bitmask) : unit = Array.fill b 0 (Array.length b) 0

let[@inline] _bitwise_helper (op : int -> int -> int) (b1 : bitmask)
    (b2 : bitmask) : bitmask =
    let n = Array.length b1 in
      for i = 0 to n - 1 do
        b1.(i) <- op b1.(i) b2.(i)
      done;
      b1

let bor = _bitwise_helper ( lor )
let band = _bitwise_helper ( land )

let b_is_zero (b : bitmask) : bool =
    let n = Array.length b in
    let exception NotZero in
    try
      for i = 0 to n - 1 do
        if b.(i) <> 0 then raise NotZero
      done;
      true
    with NotZero -> false

let b_is_non_empty_intersection (b1 : bitmask) (b2 : bitmask) : bool =
    let exception Found in
    begin try
      for i = 0 to Array.length b1 - 1 do
        if b1.(i) land b2.(i) <> 0 then raise Found
      done;
      false
    with Found -> true
    end

let b_is_active (idx : int) (b : bitmask) : bool =
    let word_idx = idx / 62 in
    let bit_idx = idx mod 62 in
      if word_idx >= Array.length b then false
      else b.(word_idx) land (1 lsl bit_idx) <> 0

let b_of_index (n : int) (idx : int) : bitmask =
    let word_idx = idx / 62 in
    let bit_idx = idx mod 62 in
    let b = bzero n in
      b.(word_idx) <- 1 lsl bit_idx;
      b
