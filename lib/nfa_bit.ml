open Regex
open Utils

(* Bit-level parallelized automaton *)

type bitmask =
    | B64 of int
    | B128 of int * int
    | B256 of int * int * int * int
    | BDynamic of int array

type bit_nfa = {
    state_c : int;
    letters_c : int;
    initials : bitmask;
    finals : bitmask;
    delta : bitmask array array;
  }

exception Final
exception Bitmask_Bad_Usage

let bzero (n : int) : bitmask =
    if n < 64 then B64 0
    else if n < 128 then B128 (0, 0)
    else if n < 256 then B256 (0, 0, 0, 0)
    else begin
      let size = n / 63 in
      let r = n mod 63 in
          if r = 0 then BDynamic (Array.make size 0)
          else BDynamic (Array.make (size + 1) 0)
    end

let _bitwise_helper (op : int -> int -> int) (b1 : bitmask) (b2 : bitmask) :
    bitmask =
    match (b1, b2) with
    | B64 i, B64 j -> B64 (op i j)
    | B128 (i1, i2), B128 (j1, j2) -> B128 (op i1 j1, op i2 j2)
    | B256 (i1, i2, i3, i4), B256 (j1, j2, j3, j4) ->
        B256 (op i1 j1, op i2 j2, op i3 j3, op i4 j4)
    | BDynamic a1, BDynamic a2 ->
        let n1 = Array.length a1 in
        let n2 = Array.length a2 in
            if n1 <> n2 then raise Bitmask_Bad_Usage
            else BDynamic (Array.init n1 (fun i -> op a1.(i) a2.(i)))
    | _ -> raise Bitmask_Bad_Usage

let bor = _bitwise_helper ( lor )
let band = _bitwise_helper ( land )

let b_is_non_empty_intersection (b1 : bitmask) (b2 : bitmask) : bool =
    match (b1, b2) with
    | B64 i, B64 j -> i land j <> 0
    | B128 (i1, i2), B128 (j1, j2) -> i1 land j1 <> 0 || i2 land j2 <> 0
    | B256 (i1, i2, i3, i4), B256 (j1, j2, j3, j4) ->
        i1 land j1 <> 0 || i2 land j2 <> 0 || i3 land j3 <> 0 || i4 land j4 <> 0
    | BDynamic a1, BDynamic a2 ->
        let exception Found in
        begin try
          Array.iteri (fun i v -> if v land a2.(i) <> 0 then raise Found) a1;
          false
        with
        | Found -> true
        | Invalid_argument _ -> raise Bitmask_Bad_Usage
        end
    | _ -> raise Bitmask_Bad_Usage

let b_is_active (idx : int) (b : bitmask) : bool =
    let word_idx = idx / 63 in
    let bit_idx = idx mod 63 in
        match b with
        | B64 i -> word_idx = 0 && i land (1 lsl bit_idx) <> 0
        | B128 (i1, i2) ->
            if word_idx = 0 then i1 land (1 lsl bit_idx) <> 0
            else if word_idx = 1 then i2 land (1 lsl bit_idx) <> 0
            else false
        | B256 (i1, i2, i3, i4) ->
            if word_idx = 0 then i1 land (1 lsl bit_idx) <> 0
            else if word_idx = 1 then i2 land (1 lsl bit_idx) <> 0
            else if word_idx = 2 then i3 land (1 lsl bit_idx) <> 0
            else if word_idx = 3 then i4 land (1 lsl bit_idx) <> 0
            else false
        | BDynamic a ->
            if word_idx >= Array.length a then false
            else a.(word_idx) land (1 lsl bit_idx) <> 0

let b_of_index (n : int) (idx : int) : bitmask =
    let word_idx = idx / 63 in
    let bit_idx = idx mod 63 in
    let b = bzero n in
        match b with
        | B64 _ -> B64 (1 lsl bit_idx)
        | B128 _ ->
            begin if word_idx = 0 then B128 (1 lsl bit_idx, 0)
            else if word_idx = 1 then B128 (0, 1 lsl bit_idx)
            else raise Bitmask_Bad_Usage
            end
        | B256 _ ->
            begin if word_idx = 0 then B256 (1 lsl bit_idx, 0, 0, 0)
            else if word_idx = 1 then B256 (0, 1 lsl bit_idx, 0, 0)
            else if word_idx = 2 then B256 (0, 0, 1 lsl bit_idx, 0)
            else if word_idx = 3 then B256 (0, 0, 0, 1 lsl bit_idx)
            else raise Bitmask_Bad_Usage
            end
        | BDynamic a ->
            a.(word_idx) <- 1 lsl bit_idx;
            BDynamic a

let bit_of_lin_regex (lr : lin_regex) (n : int) : bit_nfa =
    let firsts = first_letters lr in
    let lasts = last_letters lr in
    let pairs = pair_factors lr in
    let state_c = n + 1 in
    let delta = Array.make_matrix state_c n (bzero (n + 1)) in
    let finals = ref (bzero (n + 1)) in

    List.iter (fun j -> delta.(n).(j) <- b_of_index (n + 1) j) firsts;
    List.iter (fun (i, j) -> delta.(i).(j) <- b_of_index (n + 1) j) pairs;
    List.iter (fun i -> finals := bor !finals (b_of_index (n + 1) i)) lasts;
    if eps_in lr then finals := bor !finals (b_of_index (n + 1) n);

    {
      state_c;
      letters_c = n;
      initials = b_of_index (n + 1) n;
      finals = !finals;
      delta;
    }

let bit_decode (local : bit_nfa) (chars : g_char array) (n : int) : bit_nfa =
    let letters_c = 256 in
    let delta = Array.make_matrix local.state_c letters_c (bzero (n + 1)) in
    let zero = bzero (n + 1) in
        for i = 0 to local.state_c - 1 do
          for j = 0 to local.letters_c - 1 do
            if local.delta.(i).(j) = zero then ()
            else
              match local.delta.(i).(j) with
              | targets ->
                  begin match chars.(j) with
                  | G_Any_char ->
                      for code = 0 to letters_c - 1 do
                        delta.(i).(code) <- bor delta.(i).(code) targets
                      done
                  | G_char c ->
                      let code = Char.code c in
                          delta.(i).(code) <- bor delta.(i).(code) targets
                  end
          done
        done;
        { local with letters_c; delta }

let bit_glushkov (re : regex) (n : int) : bit_nfa =
    let lr, chars = linearise re n in
        bit_decode (bit_of_lin_regex lr n) chars (n + 1)

let _bit_delta_hat (aut : bit_nfa) (i : int) (c : char) : bitmask =
    aut.delta.(i).(Char.code c)

let bit_delta_hat_star (n : int) (aut : bit_nfa) (s : char list) : bool =
    let rec _explore (states : bitmask) (ss : char list) : unit =
        match ss with
        | [] -> ()
        | h :: t ->
            let new_states = ref (bzero (n + 1)) in
                for i = 0 to aut.state_c - 1 do
                  if b_is_active i states then
                    new_states := bor !new_states (_bit_delta_hat aut i h)
                done;
                if b_is_non_empty_intersection !new_states aut.finals then
                  raise Final
                else begin
                  new_states := bor !new_states aut.initials;
                  _explore !new_states t
                end
    in
    let start_states = ref (bzero (n + 1)) in
        try
          start_states := bor !start_states aut.initials;
          if b_is_non_empty_intersection !start_states aut.finals then
            raise Final;
          _explore !start_states s;
          false
        with Final -> true

let build_fast_automata (re : regex) (n : int) :
    bit_nfa (* NOTE: type should change with lazy dfa *) =
    bit_glushkov re n
