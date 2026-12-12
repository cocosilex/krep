open Nfa_bit_64

type bit_64_cache = {
    seed : int;
    mask : int;
    mutable count : int;
    max_load : int;
    mutable states : int array;
    mutable codes : int array;
    mutable results : int array;
  }

let[@inline] hash (seed : int) (state : int) (code : int) : int =
    let h =
        state * -2435729814726707957
        lxor (code * -1734829301847562913)
        lxor (seed * -1984756293847561831)
    in
    let h = h lxor (h lsr 30) in
    let h = h * -46588952805535 in
      h lxor (h lsr 27)

let b64_cache_create (n : int) : bit_64_cache =
    let rng = Random.State.make_self_init () in
    let seed = Random.State.bits rng in
    let cap = 1 lsl 20 in
    let max_load = max 1 (cap * 3 / 4) in

    {
      seed;
      mask = cap - 1;
      count = 0;
      max_load;
      states = Array.make cap 0;
      codes = Array.make cap (-1);
      results = Array.make cap 0;
    }

let b64_cache_reset (cache : bit_64_cache) : unit =
    cache.count <- 0;
    Array.fill cache.codes 0 (Array.length cache.codes) (-1)

(* -1 is not found, any positive int is found *)
let b64_cache_lookup (state : int) (code : int) (cache : bit_64_cache) :
    int option =
    let start = hash cache.seed state code land cache.mask in
    let rec probe (idx : int) =
        let c = cache.codes.(idx) in
          if c = -1 then None
          else if c = code && cache.states.(idx) = state then
            Some cache.results.(idx)
          else probe ((idx + 1) land cache.mask)
    in
      probe start

let b64_cache_add (state : int) (code : int) (result : int)
    (cache : bit_64_cache) : unit =
    if cache.count >= cache.max_load then b64_cache_reset cache;
    let start = hash cache.seed state code land cache.mask in
    let rec place (idx : int) =
        let c = cache.codes.(idx) in
          if c = -1 then begin
            cache.codes.(idx) <- code;
            cache.states.(idx) <- state;
            cache.results.(idx) <- result;
            cache.count <- cache.count + 1
          end
          else if c = code && cache.states.(idx) = state then ()
          else place ((idx + 1) land cache.mask)
    in
      place start

let[@inline] _bit_delta_hat (aut : bit_64_nfa) (i : int) (code : int) : int =
    aut.delta.(i).(code) lor aut.delta.(i).(256)

let bit_64_delta_hat_star_lazy (aut : bit_64_nfa) (cache : bit_64_cache)
    (s : string) : bool =
    let states = ref 0 in
    let new_states = ref 0 in
      try
        states := !states lor aut.initials;
        if !states land aut.finals <> 0 then raise Final;

        for c = 0 to String.length s - 1 do
          let code = Char.code (String.get s c) in
            new_states := 0;
            begin match b64_cache_lookup !states code cache with
            | Some i -> new_states := i
            | None ->
                for i = 0 to aut.state_c - 1 do
                  if !states land (1 lsl i) <> 0 then
                    new_states := !new_states lor _bit_delta_hat aut i code
                done;
                new_states := !new_states lor aut.initials;
                b64_cache_add !states code !new_states cache
            end;
            if !new_states land aut.finals <> 0 then raise Final
            else begin
              states := !new_states
            end
        done;
        false
      with Final -> true
