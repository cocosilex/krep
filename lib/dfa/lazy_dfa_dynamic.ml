open Nfa_bit_dynamic
open Bitmask

type bit_dynamic_cache = {
    size : int;
    tbl : (int array * char, int array) Hashtbl.t;
  }

exception Final

let bdynamic_cache_create (n : int) : bit_dynamic_cache =
    { size = n; tbl = Hashtbl.create ~random:true n }

let bdynamic_cache_lookup (state : int array) (ch : char)
    (cache : bit_dynamic_cache) : int array option =
    Hashtbl.find_opt cache.tbl (state, ch)

let bdynamic_cache_add (state : int array) (ch : char) (result : int array)
    (cache : bit_dynamic_cache) : unit =
    let state_copy = Array.copy state in
    let result_copy = Array.copy result in
      if Hashtbl.length cache.tbl > cache.size then begin
        Hashtbl.reset cache.tbl;
        (* As arrays are mutated in place later a copy is needed for the key *)
        Hashtbl.add cache.tbl (state_copy, ch) result_copy
      end
      else Hashtbl.add cache.tbl (state_copy, ch) result_copy

let[@inline] _bit_delta_hat (aut : bit_dynamic_nfa) (new_states : bitmask)
    (i : int) (code : int) : unit =
    ignore (bor new_states aut.delta.(i).(code));
    ignore (bor new_states aut.delta.(i).(256))

let bit_dynamic_delta_hat_star_lazy (n : int) (aut : bit_dynamic_nfa)
    (cache : bit_dynamic_cache) (s : string) : bool =
    let state_c = n + 1 in
    let states = bzero state_c in
    let new_states = bzero state_c in
      try
        ignore (bor states aut.initials);
        if b_is_non_empty_intersection states aut.finals then raise Final;

        String.iter
          (fun c ->
            breset new_states;
            begin match bdynamic_cache_lookup states c cache with
            | Some a -> ignore (bor new_states a)
            | None ->
                let code = Char.code c in
                  for i = 0 to aut.state_c - 1 do
                    if b_is_active i states then
                      _bit_delta_hat aut new_states i code
                  done;
                  ignore (bor new_states aut.initials);
                  bdynamic_cache_add states c new_states cache
            end;
            if b_is_non_empty_intersection new_states aut.finals then
              raise Final
            else begin
              breset states;
              ignore (bor states new_states)
            end)
          s;
        false
      with Final -> true
