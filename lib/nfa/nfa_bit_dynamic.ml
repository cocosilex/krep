open Regex

(* Bit-level parallelized automaton *)

type bitmask = int array

type bit_dynamic_nfa = {
    state_c : int;
    letters_c : int;
    initials : bitmask;
    finals : bitmask;
    delta : bitmask array array;
  }

exception Final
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

let bit_dynamic_glushkov (re : regex) (n : int) : bit_dynamic_nfa =
    let chars, firsts, lasts, pairs, e = firsts_lasts_pairs_fast re n in
    let state_c = n + 1 in
    (* The 257th is any letter *)
    let letters_c = 257 in
    let empty_mask = bzero state_c in
    let delta =
        Array.init state_c (fun _ -> Array.init letters_c (fun _ -> empty_mask))
    in

    let add_tr (i : int) (target_state : int) (ch : g_char) =
        let word_idx = target_state / 62 in
        let bit_idx = target_state mod 62 in
        let target_slot =
            match ch with G_Any_char -> 256 | G_char c -> Char.code c
        in
        let dest = delta.(i).(target_slot) in
          if dest == empty_mask then begin
            let new_mask = bzero state_c in
              new_mask.(word_idx) <- 1 lsl bit_idx;
              delta.(i).(target_slot) <- new_mask
          end
          else dest.(word_idx) <- dest.(word_idx) lor (1 lsl bit_idx)
    in

    IntSet.iter (fun j -> add_tr n j chars.(j)) firsts;
    PairSet.iter (fun (i, j) -> add_tr i j chars.(j)) pairs;

    let initials = b_of_index n n in
    let finals = bzero state_c in
      IntSet.iter
        (fun i ->
          let word_idx = i / 62 in
          let bit_idx = i mod 62 in
            finals.(word_idx) <- finals.(word_idx) lor (1 lsl bit_idx))
        lasts;

      if e then begin
        let word_idx = n / 62 in
        let bit_idx = n mod 62 in
          finals.(word_idx) <- finals.(word_idx) lor (1 lsl bit_idx)
      end;

      { state_c; letters_c; initials; finals; delta }

let _bit_delta_hat (aut : bit_dynamic_nfa) (scratch : bitmask) (i : int)
    (c : char) : bitmask =
    breset scratch;
    ignore (bor scratch aut.delta.(i).(Char.code c));
    ignore (bor scratch aut.delta.(i).(256));
    scratch

let bit_dynamic_delta_hat_star (n : int) (aut : bit_dynamic_nfa) (s : string) :
    bool =
    let state_c = n + 1 in
    let scratch = bzero state_c in
    let states = bzero state_c in
    let new_states = bzero state_c in
      try
        ignore (bor states aut.initials);
        if b_is_non_empty_intersection states aut.finals then raise Final;

        String.iter
          (fun c ->
            breset new_states;
            for i = 0 to aut.state_c - 1 do
              if b_is_active i states then
                ignore (bor new_states (_bit_delta_hat aut scratch i c))
            done;
            if b_is_non_empty_intersection new_states aut.finals then
              raise Final
            else begin
              breset states;
              ignore (bor states new_states);
              ignore (bor states aut.initials)
            end)
          s;
        false
      with Final -> true
