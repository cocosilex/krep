open Regex

type nfa = {
  state_c : int ;
  letters_c : int ;
  initials : int list ;
  finals : bool array ;
  delta : int list array array
}

(* Compute local automaton on alphabet [|0, n-1|] *)
let of_lin_regex (lr : lin_regex) (n : int) : nfa =
  let firsts = first_letters lr in
  let lasts = last_letters lr in
  let pairs = pair_factors lr in
  let state_c = n + 1 in
  let delta = Array.make_matrix state_c n [] in
  let finals = Array.make state_c false in

  List.iter (fun j -> delta.(n).(j) <- [j] ) firsts;
  List.iter (fun (i,j) -> delta.(i).(j) <- [j] ) pairs;
  List.iter (fun i -> finals.(i) <- true) lasts;
  if eps_in lr then finals.(n) <- true;

  { state_c; letters_c = n; initials = [n]; finals; delta }

(* Switch back to char *)
let decode (local : nfa) (chars : char array) : nfa =
  let letters_c = 256 in
  let delta = Array.make_matrix local.state_c letters_c [] in
  for i = 0 to local.state_c - 1 do
    for j = 0 to local.letters_c - 1 do
      match local.delta.(i).(j) with
      | [] -> ()
      | targets ->
        if chars.(j) = '.' then
          for code = 0 to letters_c - 1 do
            delta.(i).(code) <- targets @ delta.(i).(code)
          done
        else
          let code = Char.code chars.(j) in
          delta.(i).(code) <- targets @ delta.(i).(code)
    done
  done;
  { local with letters_c; delta }

let glushkov (re : regex) (n : int) : nfa =
  let lr, chars = linearise re n in
  decode (of_lin_regex lr n) chars
    

