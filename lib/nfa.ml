open Regex
open Utils

(* Automata used in --slow *)

type nfa = {
    state_c : int;
    letters_c : int;
    initials : int list;
    finals : bool array;
    delta : int list array array;
  }

exception Final

(* Compute local automaton on alphabet [|0, n-1|] *)
let of_lin_regex (lr : lin_regex) (n : int) : nfa =
    let firsts = first_letters lr in
    let lasts = last_letters lr in
    let pairs = pair_factors lr in
    let state_c = n + 1 in
    let delta = Array.make_matrix state_c n [] in
    let finals = Array.make state_c false in

    List.iter (fun j -> delta.(n).(j) <- [ j ]) firsts;
    List.iter (fun (i, j) -> delta.(i).(j) <- [ j ]) pairs;
    List.iter (fun i -> finals.(i) <- true) lasts;
    if eps_in lr then finals.(n) <- true;

    { state_c; letters_c = n; initials = [ n ]; finals; delta }

(* Switch back to char *)
let decode (local : nfa) (chars : g_char array) : nfa =
    let letters_c = 256 in
    let delta = Array.make_matrix local.state_c letters_c [] in
        for i = 0 to local.state_c - 1 do
          for j = 0 to local.letters_c - 1 do
            match local.delta.(i).(j) with
            | [] -> ()
            | targets ->
                begin match chars.(j) with
                | G_Any_char ->
                    for code = 0 to letters_c - 1 do
                      delta.(i).(code) <- targets @ delta.(i).(code)
                    done
                | G_char c ->
                    let code = Char.code c in
                        delta.(i).(code) <- targets @ delta.(i).(code)
                end
          done
        done;
        { local with letters_c; delta }

let glushkov (re : regex) (n : int) : nfa =
    let lr, chars = linearise re n in
        decode (of_lin_regex lr n) chars

let delta_hat (aut : nfa) (i : int) (c : char) : bool array =
    let states = Array.make aut.state_c false in
        Utils.insert_list_in_array states aut.delta.(i).(Char.code c);
        states

let delta_hat_star (aut : nfa) (s : char list) : bool =
    let rec _explore (states : bool array) (ss : char list) : unit =
        match ss with
        | [] -> ()
        | h :: t ->
            let new_states = Array.make aut.state_c false in
                for i = 0 to aut.state_c - 1 do
                  if states.(i) then
                    Utils.array_or (delta_hat aut i h) new_states
                done;
                if Utils.array_intersect new_states aut.finals then raise Final
                else begin
                  Utils.insert_list_in_array new_states aut.initials;
                  _explore new_states t
                end
    in
    let start_states = Array.make aut.state_c false in
        try
          Utils.insert_list_in_array start_states aut.initials;
          if Utils.array_intersect start_states aut.finals then raise Final;
          _explore start_states s;
          false
        with Final -> true

(* Bit-level parallelized automata *)
(* Only works when state_c < 64 *)

type bit_nfa = {
    state_c : int;
    letters_c : int;
    initials : int; (* bitmask *)
    finals : int; (* bitmask *)
    delta : int array array; (* delta.(state).(char) = dst_bitmask *)
  }

let bit_of_lin_regex (lr : lin_regex) (n : int) : bit_nfa =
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

let bit_decode (local : bit_nfa) (chars : g_char array) : bit_nfa =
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

let bit_glushkov (re : regex) (n : int) : bit_nfa =
    let lr, chars = linearise re n in
        bit_decode (bit_of_lin_regex lr n) chars

let bit_delta_hat (aut : bit_nfa) (i : int) (c : char) : int =
    aut.delta.(i).(Char.code c)

let bit_delta_hat_star (aut : bit_nfa) (s : char list) : bool =
    let rec _explore (states : int) (ss : char list) : unit =
        match ss with
        | [] -> ()
        | h :: t ->
            let new_states = ref 0 in
                for i = 0 to aut.state_c - 1 do
                  if states land (1 lsl i) <> 0 then
                    new_states := !new_states lor bit_delta_hat aut i h
                done;
                if !new_states land aut.finals <> 0 then raise Final
                else begin
                  new_states := !new_states lor aut.initials;
                  _explore !new_states t
                end
    in
    let start_states = ref 0 in
        try
          start_states := !start_states lor aut.initials;
          if !start_states land aut.finals <> 0 then raise Final;
          _explore !start_states s;
          false
        with Final -> true

let build_fast_automata (re : regex) (n : int) :
    bit_nfa (* NOTE: type should change with lazy dfa *) =
    if n > 62 then failwith "too many letters: not yet implemented"
    else bit_glushkov re n
