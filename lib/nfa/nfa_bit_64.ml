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

let bit_of_lin_regex (lr : lin_regex) (n : int) : bit_64_nfa =
    let firsts = first_letters lr in
    let lasts = last_letters lr in
    let pairs = pair_factors lr in
    let state_c = n + 1 in
    let delta = Array.make_matrix state_c n 0 in
    let finals = ref 0 in

    List.iter (fun j -> delta.(n).(j) <- 1 lsl j) firsts;
    List.iter (fun (i, j) -> delta.(i).(j) <- 1 lsl j) pairs;
    List.iter (fun i -> finals := !finals lor (1 lsl i)) lasts;
    if eps_in lr then finals := !finals lor (1 lsl n);

    { state_c; letters_c = n; initials = 1 lsl n; finals = !finals; delta }

let bit_decode (local : bit_64_nfa) (chars : g_char array) : bit_64_nfa =
    let letters_c = 256 in
    let delta = Array.make_matrix local.state_c letters_c 0 in
        for i = 0 to local.state_c - 1 do
          for j = 0 to local.letters_c - 1 do
            match local.delta.(i).(j) with
            | 0 -> ()
            | targets ->
                begin match chars.(j) with
                | G_Any_char ->
                    for code = 0 to letters_c - 1 do
                      delta.(i).(code) <- delta.(i).(code) lor targets
                    done
                | G_char c ->
                    let code = Char.code c in
                        delta.(i).(code) <- delta.(i).(code) lor targets
                end
          done
        done;
        { local with letters_c; delta }

let bit_64_glushkov (re : regex) (n : int) : bit_64_nfa =
    let lr, chars = linearise re n in
        bit_decode (bit_of_lin_regex lr n) chars

let _bit_delta_hat (aut : bit_64_nfa) (i : int) (c : char) : int =
    aut.delta.(i).(Char.code c)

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
