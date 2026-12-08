open Regex

(* Bit-level parallelized automaton *)
(* Only works when state_c < 64 *)

type bit_64_nfa = {
    state_c : int;
    letters_c : int;
    initials : int; (* bitmask *)
    finals : int; (* bitmask *)
    delta : int array array; (* delta.(state).(char) = dst_bitmask *)
  }

exception Final

let bit_64_glushkov (re : regex) (n : int) : bit_64_nfa =
    let chars, firsts, lasts, pairs, e = firsts_lasts_pairs_fast re n in
    let state_c = n + 1 in
    (* The 257th is any letter *)
    let letters_c = 257 in
    let delta = Array.make_matrix state_c letters_c 0 in

    let add_tr (i : int) (target_state : int) (ch : g_char) =
        begin match ch with
        | G_Any_char ->
            delta.(i).(256) <- delta.(i).(256) lor (1 lsl target_state)
        | G_char c ->
            let code = Char.code c in
              delta.(i).(code) <- delta.(i).(code) lor (1 lsl target_state)
        end
    in

    IntSet.iter (fun j -> add_tr n j chars.(j)) firsts;
    PairSet.iter (fun (i, j) -> add_tr i j chars.(j)) pairs;

    let initials = 1 lsl n in
    let finals = ref 0 in
      IntSet.iter (fun i -> finals := !finals lor (1 lsl i)) lasts;

      if e then finals := !finals lor (1 lsl n);

      { state_c; letters_c; initials; finals = !finals; delta }

(* The functions below are not used anymore in favor of the lazy versions *)
let _bit_delta_hat (aut : bit_64_nfa) (i : int) (c : char) : int =
    aut.delta.(i).(Char.code c) lor aut.delta.(i).(256)

let bit_64_delta_hat_star (aut : bit_64_nfa) (s : string) : bool =
    let states = ref 0 in
      try
        states := !states lor aut.initials;
        if !states land aut.finals <> 0 then raise Final;

        String.iter
          (fun c ->
            let new_states = ref 0 in
              for i = 0 to aut.state_c - 1 do
                if !states land (1 lsl i) <> 0 then
                  new_states := !new_states lor _bit_delta_hat aut i c
              done;
              if !new_states land aut.finals <> 0 then raise Final
              else begin
                states := !new_states lor aut.initials
              end)
          s;
        false
      with Final -> true
