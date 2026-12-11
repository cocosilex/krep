open Nfa_bit_64

type bit_64_cache = { size : int; tbl : (int * char, int) Hashtbl.t }

let b64_cache_create (n : int) : bit_64_cache =
    { size = n; tbl = Hashtbl.create ~random:true n }

let b64_cache_lookup (state : int) (ch : char) (cache : bit_64_cache) :
    int option =
    Hashtbl.find_opt cache.tbl (state, ch)

let b64_cache_add (state : int) (ch : char) (result : int)
    (cache : bit_64_cache) : unit =
    if Hashtbl.length cache.tbl > cache.size then begin
      Hashtbl.reset cache.tbl;
      Hashtbl.add cache.tbl (state, ch) result
    end
    else Hashtbl.add cache.tbl (state, ch) result

let _bit_delta_hat (aut : bit_64_nfa) (i : int) (code : int) : int =
    aut.delta.(i).(code) lor aut.delta.(i).(256)

let bit_64_delta_hat_star_lazy (aut : bit_64_nfa) (cache : bit_64_cache)
    (s : string) : bool =
    let states = ref 0 in
      try
        states := !states lor aut.initials;
        if !states land aut.finals <> 0 then raise Final;

        String.iter
          (fun c ->
            let code = Char.code c in
            let new_states = ref 0 in
              begin match b64_cache_lookup !states c cache with
              | Some i -> new_states := i
              | None ->
                  for i = 0 to aut.state_c - 1 do
                    if !states land (1 lsl i) <> 0 then
                      new_states := !new_states lor _bit_delta_hat aut i code
                  done;
                  b64_cache_add !states c (!new_states lor aut.initials) cache
              end;
              if !new_states land aut.finals <> 0 then raise Final
              else begin
                states := !new_states lor aut.initials
              end)
          s;
        false
      with Final -> true
