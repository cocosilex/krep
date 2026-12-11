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
    if Hashtbl.length cache.tbl > cache.size then begin
      Hashtbl.reset cache.tbl;
      let state_copy = Array.copy state in
        (* As arrays are mutated in place later a copy is needed for the key *)
        Hashtbl.add cache.tbl (state_copy, ch) result
    end
    else
      let state_copy = Array.copy state in
        Hashtbl.add cache.tbl (state_copy, ch) result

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
            let code = Char.code c in
              breset new_states;
              begin match bdynamic_cache_lookup states c cache with
              | Some a -> ignore (bor new_states a)
              | None ->
                  for i = 0 to aut.state_c - 1 do
                    if b_is_active i states then
                      _bit_delta_hat aut new_states i code
                  done;
                  bdynamic_cache_add states c
                    (bor new_states aut.initials)
                    cache
              end;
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
