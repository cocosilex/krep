type regex =
    | Letter of char
    | Concat of regex * regex
    | Or of regex * regex
    | Star of regex
    | Any_letter
    | Epsilon
    | Empty

type g_char = G_Any_char | G_char of char

type lin_regex =
    | Letter_l of int
    | Concat_l of lin_regex * lin_regex
    | Or_l of lin_regex * lin_regex
    | Star_l of lin_regex
    | Epsilon_l
    | Empty_l

let linearise (r : regex) (n : int) : lin_regex * g_char array =
    let a = Array.make n G_Any_char in
    let c = ref 0 in
    let rec _rebuild r =
        match r with
        | Epsilon -> Epsilon_l
        | Empty -> Empty_l
        | Any_letter ->
            (* a.(!c) <- G_Any_char; *)
            incr c;
            Letter_l (!c - 1)
        | Letter i ->
            a.(!c) <- G_char i;
            incr c;
            Letter_l (!c - 1)
        | Star sr -> Star_l (_rebuild sr)
        | Or (r1, r2) ->
            let l1 = _rebuild r1 in
            let l2 = _rebuild r2 in
                Or_l (l1, l2)
        | Concat (r1, r2) ->
            let l1 = _rebuild r1 in
            let l2 = _rebuild r2 in
                Concat_l (l1, l2)
    in
        (_rebuild r, a)

let rec is_empty (lr : lin_regex) : bool =
    match lr with
    | Empty_l -> true
    | Epsilon_l | Letter_l _ | Star_l _ -> false
    | Concat_l (r1, r2) -> is_empty r1 || is_empty r2
    | Or_l (r1, r2) -> is_empty r1 && is_empty r2

let rec eps_in (lr : lin_regex) : bool =
    match lr with
    | Empty_l | Letter_l _ -> false
    | Epsilon_l | Star_l _ -> true
    | Concat_l (r1, r2) -> eps_in r1 && eps_in r2
    | Or_l (r1, r2) -> eps_in r1 || eps_in r2

let rec first_letters (lr : lin_regex) : int list =
    match lr with
    | Epsilon_l | Empty_l -> []
    | Letter_l i -> [ i ]
    | Or_l (r1, r2) -> first_letters r1 @ first_letters r2
    | Concat_l (r1, r2) ->
        (* if is_empty r1 || is_empty r2 then [] Should not happen as parse does not create any Empty *)
        if eps_in r1 then first_letters r1 @ first_letters r2
        else first_letters r1
    | Star_l sr -> first_letters sr

let rec last_letters (lr : lin_regex) : int list =
    match lr with
    | Epsilon_l | Empty_l -> []
    | Letter_l i -> [ i ]
    | Or_l (r1, r2) -> last_letters r1 @ last_letters r2
    | Concat_l (r1, r2) ->
        (* if is_empty r1 || is_empty r2 then [] Should not happen as parse does not create any Empty *)
        if eps_in r2 then last_letters r1 @ last_letters r2 else last_letters r2
    | Star_l sr -> last_letters sr

(* List may contains doubles, shouldn't be a problem *)
let rec pair_factors (lr : lin_regex) : (int * int) list =
    let product (l1 : int list) (l2 : int list) : (int * int) list =
        List.concat_map (fun i -> List.map (fun j -> (i, j)) l2) l1
    in
        match lr with
        | Epsilon_l | Empty_l | Letter_l _ -> []
        | Or_l (r1, r2) -> pair_factors r1 @ pair_factors r2
        | Concat_l (r1, r2) ->
            pair_factors r1 @ pair_factors r2
            @ product (last_letters r1) (first_letters r2)
        | Star_l sr ->
            pair_factors sr @ product (last_letters sr) (first_letters sr)
