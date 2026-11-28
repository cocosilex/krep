type regex =
  | Letter of char
  | Concat of regex * regex
  | Or of regex * regex
  | Star of regex
  | Any_letter
  | Epsilon
  | Empty

type lin_regex =
  | Letter_l of int
  | Concat_l of lin_regex * lin_regex
  | Or_l of lin_regex * lin_regex
  | Star_l of lin_regex
  | Any_letter_l
  | Epsilon_l
  | Empty_l

exception All_Letters
exception Parsing_Error

let parse (input : string) : regex * int =
  let s = Stack.create () in
  let n = String.length input in
  let l_c = ref 0 in
  if n = 0 then (Epsilon, 0) else begin
    try 
      for i = 0 to n - 1 do
        match String.get input i with
        | '*' ->
          let e1 = Stack.pop s in
          Stack.push (Star e1) s
        | '?' ->
          let e1 = Stack.pop s in
          Stack.push (Or (e1,Epsilon)) s
        | '@' ->
          let e1 = Stack.pop s in
          let e2 = Stack.pop s in
          Stack.push (Concat (e2, e1)) s
        | '|' ->
          let e1 = Stack.pop s in
          let e2 = Stack.pop s in
          Stack.push (Or (e2, e1)) s
        | '.' ->
          Stack.push Any_letter s
        | c -> incr l_c ;
          Stack.push (Letter c) s
      done;
      (Stack.pop s, !l_c)
    with
    | Stack.Empty -> raise Parsing_Error
  end

let linearise (r: regex) (n :int) : (lin_regex * char array) =
  let a = Array.make n ' ' in
  let c = ref 0 in
  let rec _rebuild r = match r with
    | Epsilon -> Epsilon_l
    | Empty -> Empty_l
    | Any_letter -> Any_letter_l
    | Letter i -> a.(!c) <- i ; incr c; Letter_l (!c - 1)
    | Star sr -> Star_l (_rebuild sr)
    | Or (r1,r2) ->
      let l1 = _rebuild r1 in
      let l2 = _rebuild r2 in
      Or_l (l1, l2)
    | Concat (r1,r2) ->
      let l1 = _rebuild r1 in
      let l2 = _rebuild r2 in
      Concat_l (l1, l2)
  in (_rebuild r, a)

let rec is_empty (lr: lin_regex) : bool = match lr with
  | Empty_l -> true
  | Epsilon_l | Letter_l _ | Any_letter_l | Star_l _ -> false
  | Concat_l (r1,r2) -> is_empty r1 || is_empty r2
  | Or_l (r1,r2) -> is_empty r1 && is_empty r2

let rec eps_in (lr: lin_regex) : bool = match lr with
  | Empty_l | Letter_l _ | Any_letter_l -> false
  | Epsilon_l | Star_l _ -> true
  | Concat_l (r1,r2) -> eps_in r1 && eps_in r2
  | Or_l (r1, r2) -> eps_in r1 || eps_in r2

let rec first_letters (lr: lin_regex) : int list = match lr with
  | Epsilon_l | Empty_l -> []
  | Letter_l i -> [i]
  | Any_letter_l -> raise All_Letters
  | Or_l (r1, r2) -> (first_letters r1) @ (first_letters r2)
  | Concat_l (r1, r2) ->
    (* if is_empty r1 || is_empty r2 then [] Should not happen as parse does not create any Empty *)
    if eps_in r1 then first_letters r1 @ first_letters r2
    else first_letters r1
  | Star_l sr -> first_letters sr
   
let rec last_letters (lr: lin_regex) : int list = match lr with
  | Epsilon_l | Empty_l -> []
  | Letter_l i -> [i]
  | Any_letter_l -> raise All_Letters
  | Or_l (r1, r2) -> (last_letters r1) @ (last_letters r2)
  | Concat_l (r1, r2) ->
    (* if is_empty r1 || is_empty r2 then [] Should not happen as parse does not create any Empty *)
    if eps_in r2 then last_letters r1 @ last_letters r2
    else last_letters r2
  | Star_l sr -> last_letters sr
   
(* List may contains doubles, shouldn't be a problem *)
let rec pair_factors (lr : lin_regex) : (int * int) list =
  let product (l1 : int list) (l2 : int list) : (int * int) list =
  List.concat_map (fun i -> List.map (fun j -> (i, j)) l2) l1
  in
  match lr with
  | Epsilon_l | Empty_l | Letter_l _ | Any_letter_l -> []
  | Or_l (r1, r2) -> pair_factors r1 @ pair_factors r2
  | Concat_l (r1, r2) ->
    pair_factors r1 @ pair_factors r2 @ product  (last_letters r1) (first_letters r2)
  | Star_l sr -> pair_factors sr @ product (last_letters sr) (first_letters sr)
