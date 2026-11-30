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

type local_nfa = {
    state_c : int;
    letters_c : int;
    initials : int;
    finals : bool array;
    delta : int option array array;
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

let bit_of_lin_regex (lr : lin_regex) (n : int) : local_nfa =
    let firsts = first_letters lr in
    let lasts = last_letters lr in
    let pairs = pair_factors lr in
    let state_c = n + 1 in
    (* let delta = Array.make_matrix state_c n (bzero (n + 1)) in *)
    let delta = Array.make_matrix state_c n None in
    let finals = Array.make state_c false in

    List.iter (fun j -> delta.(n).(j) <- Some j) firsts;
    List.iter (fun (i, j) -> delta.(i).(j) <- Some j) pairs;
    List.iter (fun i -> finals.(i) <- true) lasts;
    if eps_in lr then finals.(n) <- true;

    { state_c; letters_c = n; initials = n; finals; delta }

let bit_decode (local : local_nfa) (chars : g_char array) (n : int) :
    bit_dynamic_nfa =
    let letters_c = 256 in
    let empty_mask = bzero (n + 1) in
    (* let delta = Array.make_matrix local.state_c letters_c (bzero (n + 1)) in *)
    let delta =
        Array.init local.state_c (fun _ ->
            Array.init letters_c (fun _ -> empty_mask))
    in

    for i = 0 to local.state_c - 1 do
      for j = 0 to local.letters_c - 1 do
        match local.delta.(i).(j) with
        | None -> ()
        | Some target_state -> (
            let target_mask = b_of_index n target_state in
                match chars.(j) with
                | G_Any_char ->
                    for code = 0 to letters_c - 1 do
                      if delta.(i).(code) == empty_mask then
                        delta.(i).(code) <- bzero (n + 1);
                      ignore (bor delta.(i).(code) target_mask)
                    done
                | G_char c ->
                    let code = Char.code c in
                        if delta.(i).(code) == empty_mask then
                          delta.(i).(code) <- bzero (n + 1);
                        ignore (bor delta.(i).(code) target_mask))
      done
    done;

    let initials = b_of_index n local.initials in
    let finals = bzero (n + 1) in
        for i = 0 to local.state_c - 1 do
          if local.finals.(i) then ignore (bor finals (b_of_index n i))
        done;

        { state_c = local.state_c; letters_c; initials; finals; delta }

let bit_dynamic_glushkov (re : regex) (n : int) : bit_dynamic_nfa =
    let lr, chars = linearise re n in
        bit_decode (bit_of_lin_regex lr n) chars n

let _bit_delta_hat (aut : bit_dynamic_nfa) (i : int) (c : char) : bitmask =
    aut.delta.(i).(Char.code c)

let bit_dynamic_delta_hat_star (n : int) (aut : bit_dynamic_nfa) (s : string) :
    bool =
    let states_c = n + 1 in
    let states = bzero states_c in
    let new_states = bzero states_c in
        try
          ignore (bor states aut.initials);
          if b_is_non_empty_intersection states aut.finals then raise Final;

          String.iter
            (fun c ->
              breset new_states;
              for i = 0 to aut.state_c - 1 do
                if b_is_active i states then
                  ignore (bor new_states (_bit_delta_hat aut i c))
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
