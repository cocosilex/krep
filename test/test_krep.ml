open Krep

let run name f =
  try f ()
  with e ->
    Printf.eprintf "[FAIL] %s\n%!" name;
    raise e

let test_parse_rpn () =
  assert (Regex.parse "" = (Regex.Epsilon, 0));
  assert (Regex.parse "a" = (Regex.Letter 'a', 1));
  assert (Regex.parse "." = (Regex.Any_letter, 0));
  assert (Regex.parse "ab@" = (Regex.Concat (Regex.Letter 'a', Regex.Letter 'b'), 2));
  assert (Regex.parse "ab|" = (Regex.Or (Regex.Letter 'a', Regex.Letter 'b'), 2));
  assert (Regex.parse "ab@c|*" = (Regex.Star (Regex.Or (Regex.Concat (Regex.Letter 'a', Regex.Letter 'b'), Regex.Letter 'c')), 3));
  assert (Regex.parse "a?" = (Regex.Or (Regex.Letter 'a', Regex.Epsilon), 1));
  assert (Regex.parse "a?*" = (Regex.Star (Regex.Or (Regex.Letter 'a', Regex.Epsilon)), 1));
  assert (Regex.parse "ab@c@" = (Regex.Concat (Regex.Concat (Regex.Letter 'a', Regex.Letter 'b'), Regex.Letter 'c'), 3));
  assert (Regex.parse "abc@@" = (Regex.Concat (Regex.Letter 'a', Regex.Concat (Regex.Letter 'b', Regex.Letter 'c')), 3));
  assert (Regex.parse "ab|c@" = (Regex.Concat (Regex.Or (Regex.Letter 'a', Regex.Letter 'b'), Regex.Letter 'c'), 3));
  assert (Regex.parse "abc@|" = (Regex.Or (Regex.Letter 'a', Regex.Concat (Regex.Letter 'b', Regex.Letter 'c')), 3));
  assert (Regex.parse "a*b?@" = (Regex.Concat (Regex.Star (Regex.Letter 'a'), Regex.Or (Regex.Letter 'b', Regex.Epsilon)), 2));
  assert (Regex.parse ".*a@b@a@.*@" = (Regex.Concat (Regex.Concat (Regex.Concat (Regex.Concat (Regex.Star Regex.Any_letter, Regex.Letter 'a'), Regex.Letter 'b'), Regex.Letter 'a'), Regex.Star Regex.Any_letter), 3))

let test_linearise () =
  assert (Regex.linearise Regex.Epsilon 0 = (Regex.Epsilon_l, [||]));
  assert (Regex.linearise Regex.Empty 0 = (Regex.Empty_l, [||]));
  assert (Regex.linearise Regex.Any_letter 0 = (Regex.Any_letter_l, [||]));
  assert (Regex.linearise (Regex.Letter 'a') 1 = (Regex.Letter_l 0, [|'a'|]));
  assert (Regex.linearise (Regex.Concat (Regex.Letter 'a', Regex.Letter 'b')) 2 = (Regex.Concat_l (Regex.Letter_l 0, Regex.Letter_l 1), [|'a'; 'b'|]));
  assert (Regex.linearise (Regex.Or (Regex.Letter 'a', Regex.Letter 'a')) 2 = (Regex.Or_l (Regex.Letter_l 0, Regex.Letter_l 1), [|'a'; 'a'|]));
  assert (Regex.linearise (Regex.Star (Regex.Or (Regex.Concat (Regex.Letter 'a', Regex.Letter 'b'), Regex.Letter 'c'))) 3 = (Regex.Star_l (Regex.Or_l (Regex.Concat_l (Regex.Letter_l 0, Regex.Letter_l 1), Regex.Letter_l 2)), [|'a'; 'b'; 'c'|]));
  assert (Regex.linearise (Regex.Concat (Regex.Star Regex.Any_letter, Regex.Concat (Regex.Letter 'a', Regex.Letter 'b'))) 2 = (Regex.Concat_l (Regex.Star_l Regex.Any_letter_l, Regex.Concat_l (Regex.Letter_l 0, Regex.Letter_l 1)), [|'a'; 'b'|]))

let test_is_empty () =
  assert (Regex.is_empty Regex.Empty_l = true);
  assert (Regex.is_empty Regex.Epsilon_l = false);
  assert (Regex.is_empty (Regex.Letter_l 1) = false);
  assert (Regex.is_empty Regex.Any_letter_l = false);
  assert (Regex.is_empty (Regex.Star_l Regex.Empty_l) = false);
  assert (Regex.is_empty (Regex.Concat_l (Regex.Empty_l, Regex.Letter_l 1)) = true);
  assert (Regex.is_empty (Regex.Concat_l (Regex.Letter_l 1, Regex.Empty_l)) = true);
  assert (Regex.is_empty (Regex.Concat_l (Regex.Letter_l 1, Regex.Letter_l 2)) = false);
  assert (Regex.is_empty (Regex.Or_l (Regex.Empty_l, Regex.Empty_l)) = true);
  assert (Regex.is_empty (Regex.Or_l (Regex.Empty_l, Regex.Letter_l 1)) = false)

let test_eps_in () =
  assert (Regex.eps_in Regex.Empty_l = false);
  assert (Regex.eps_in Regex.Epsilon_l = true);
  assert (Regex.eps_in (Regex.Letter_l 1) = false);
  assert (Regex.eps_in Regex.Any_letter_l = false);
  assert (Regex.eps_in (Regex.Star_l (Regex.Letter_l 1)) = true);
  assert (Regex.eps_in (Regex.Star_l Regex.Empty_l) = true);
  assert (Regex.eps_in (Regex.Concat_l (Regex.Epsilon_l, Regex.Star_l (Regex.Letter_l 1))) = true);
  assert (Regex.eps_in (Regex.Concat_l (Regex.Star_l (Regex.Letter_l 1), Regex.Letter_l 2)) = false);
  assert (Regex.eps_in (Regex.Or_l (Regex.Letter_l 1, Regex.Star_l (Regex.Letter_l 2))) = true);
  assert (Regex.eps_in (Regex.Or_l (Regex.Letter_l 1, Regex.Letter_l 2)) = false)

let test_first_letters () =
  assert (Regex.first_letters Regex.Empty_l = []);
  assert (Regex.first_letters Regex.Epsilon_l = []);
  assert (Regex.first_letters (Regex.Letter_l 1) = [1]);
  assert (Regex.first_letters (Regex.Star_l (Regex.Letter_l 2)) = [2]);
  assert (Regex.first_letters (Regex.Or_l (Regex.Letter_l 1, Regex.Letter_l 2)) = [1; 2]);
  assert (Regex.first_letters (Regex.Concat_l (Regex.Letter_l 1, Regex.Letter_l 2)) = [1]);
  assert (Regex.first_letters (Regex.Concat_l (Regex.Star_l (Regex.Letter_l 1), Regex.Letter_l 2)) = [1; 2]);
  assert (Regex.first_letters (Regex.Concat_l (Regex.Or_l (Regex.Letter_l 1, Regex.Epsilon_l), Regex.Letter_l 2)) = [1; 2]);
  assert (match Regex.first_letters Regex.Any_letter_l with exception Regex.All_Letters -> true | _ -> false)

let test_last_letters () =
  assert (Regex.last_letters Regex.Empty_l = []);
  assert (Regex.last_letters Regex.Epsilon_l = []);
  assert (Regex.last_letters (Regex.Letter_l 1) = [1]);
  assert (Regex.last_letters (Regex.Star_l (Regex.Letter_l 2)) = [2]);
  assert (Regex.last_letters (Regex.Or_l (Regex.Letter_l 1, Regex.Letter_l 2)) = [1; 2]);
  assert (Regex.last_letters (Regex.Concat_l (Regex.Letter_l 1, Regex.Letter_l 2)) = [2]);
  assert (Regex.last_letters (Regex.Concat_l (Regex.Letter_l 1, Regex.Star_l (Regex.Letter_l 2))) = [1; 2]);
  assert (Regex.last_letters (Regex.Concat_l (Regex.Letter_l 1, Regex.Or_l (Regex.Letter_l 2, Regex.Epsilon_l))) = [1; 2]);
  assert (match Regex.last_letters Regex.Any_letter_l with exception Regex.All_Letters -> true | _ -> false)

let test_pair_factors () =
  let norm l = List.sort_uniq compare l in
  assert (norm (Regex.pair_factors Regex.Empty_l) = []);
  assert (norm (Regex.pair_factors Regex.Epsilon_l) = []);
  assert (norm (Regex.pair_factors (Regex.Letter_l 0)) = []);
  assert (norm (Regex.pair_factors (Regex.Or_l (Regex.Letter_l 0, Regex.Letter_l 1))) = []);
  assert (norm (Regex.pair_factors (Regex.Concat_l (Regex.Letter_l 0, Regex.Letter_l 1))) = [(0, 1)]);
  assert (norm (Regex.pair_factors (Regex.Star_l (Regex.Letter_l 0))) = [(0, 0)]);
  assert (norm (Regex.pair_factors (Regex.Concat_l (Regex.Star_l (Regex.Letter_l 0), Regex.Letter_l 1))) = [(0, 0); (0, 1)]);
  assert (norm (Regex.pair_factors (Regex.Concat_l (Regex.Letter_l 0, Regex.Concat_l (Regex.Or_l (Regex.Letter_l 1, Regex.Epsilon_l), Regex.Letter_l 2)))) = [(0, 1); (0, 2); (1, 2)]);
  assert (norm (Regex.pair_factors (Regex.Star_l (Regex.Or_l (Regex.Concat_l (Regex.Letter_l 0, Regex.Letter_l 1), Regex.Letter_l 2)))) = [(0, 1); (1, 0); (1, 2); (2, 0); (2, 2)])

let () =
  run "test_parse_rpn" test_parse_rpn;
  run "test_linearise" test_linearise;
  run "test_is_empty" test_is_empty;
  run "test_eps_in" test_eps_in;
  run "test_first_letters" test_first_letters;
  run "test_last_letters" test_last_letters;
  print_endline "OK"
