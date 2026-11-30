open Regex
open Utils

(* Automaton used in --slow *)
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
