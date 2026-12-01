open Krep

let test_linearise () =
    assert (Regex.linearise Regex.Epsilon 0 = (Regex.Epsilon_l, [||]));
    assert (Regex.linearise Regex.Empty 0 = (Regex.Empty_l, [||]));
    assert (
      Regex.linearise (Regex.Letter 'a') 1 = (Regex.Letter_l 0, [| G_char 'a' |]));
    assert (
      Regex.linearise (Regex.Concat (Regex.Letter 'a', Regex.Letter 'b')) 2
      = ( Regex.Concat_l (Regex.Letter_l 0, Regex.Letter_l 1),
          [| G_char 'a'; G_char 'b' |] ));
    assert (
      Regex.linearise (Regex.Or (Regex.Letter 'a', Regex.Letter 'a')) 2
      = ( Regex.Or_l (Regex.Letter_l 0, Regex.Letter_l 1),
          [| G_char 'a'; G_char 'a' |] ));
    assert (
      Regex.linearise
        (Regex.Star
           (Regex.Or
              ( Regex.Concat (Regex.Letter 'a', Regex.Letter 'b'),
                Regex.Letter 'c' )))
        3
      = ( Regex.Star_l
            (Regex.Or_l
               ( Regex.Concat_l (Regex.Letter_l 0, Regex.Letter_l 1),
                 Regex.Letter_l 2 )),
          [| G_char 'a'; G_char 'b'; G_char 'c' |] ))

let test_is_empty () =
    assert (Regex.is_empty Regex.Empty_l = true);
    assert (Regex.is_empty Regex.Epsilon_l = false);
    assert (Regex.is_empty (Regex.Letter_l 1) = false);
    assert (Regex.is_empty (Regex.Star_l Regex.Empty_l) = false);
    assert (
      Regex.is_empty (Regex.Concat_l (Regex.Empty_l, Regex.Letter_l 1)) = true);
    assert (
      Regex.is_empty (Regex.Concat_l (Regex.Letter_l 1, Regex.Empty_l)) = true);
    assert (
      Regex.is_empty (Regex.Concat_l (Regex.Letter_l 1, Regex.Letter_l 2))
      = false);
    assert (Regex.is_empty (Regex.Or_l (Regex.Empty_l, Regex.Empty_l)) = true);
    assert (
      Regex.is_empty (Regex.Or_l (Regex.Empty_l, Regex.Letter_l 1)) = false)

let test_eps_in () =
    assert (Regex.eps_in Regex.Empty_l = false);
    assert (Regex.eps_in Regex.Epsilon_l = true);
    assert (Regex.eps_in (Regex.Letter_l 1) = false);
    assert (Regex.eps_in (Regex.Star_l (Regex.Letter_l 1)) = true);
    assert (Regex.eps_in (Regex.Star_l Regex.Empty_l) = true);
    assert (
      Regex.eps_in
        (Regex.Concat_l (Regex.Epsilon_l, Regex.Star_l (Regex.Letter_l 1)))
      = true);
    assert (
      Regex.eps_in
        (Regex.Concat_l (Regex.Star_l (Regex.Letter_l 1), Regex.Letter_l 2))
      = false);
    assert (
      Regex.eps_in
        (Regex.Or_l (Regex.Letter_l 1, Regex.Star_l (Regex.Letter_l 2)))
      = true);
    assert (
      Regex.eps_in (Regex.Or_l (Regex.Letter_l 1, Regex.Letter_l 2)) = false)

let test_first_letters () =
    let eq s l = Regex.IntSet.equal s (Regex.IntSet.of_list l) in
      assert (eq (Regex.first_letters Regex.Empty_l) []);
      assert (eq (Regex.first_letters Regex.Epsilon_l) []);
      assert (eq (Regex.first_letters (Regex.Letter_l 1)) [ 1 ]);
      assert (eq (Regex.first_letters (Regex.Star_l (Regex.Letter_l 2))) [ 2 ]);
      assert (
        eq
          (Regex.first_letters
             (Regex.Or_l (Regex.Letter_l 1, Regex.Letter_l 2)))
          [ 1; 2 ]);
      assert (
        eq
          (Regex.first_letters
             (Regex.Concat_l (Regex.Letter_l 1, Regex.Letter_l 2)))
          [ 1 ]);
      assert (
        eq
          (Regex.first_letters
             (Regex.Concat_l (Regex.Star_l (Regex.Letter_l 1), Regex.Letter_l 2)))
          [ 1; 2 ]);
      assert (
        eq
          (Regex.first_letters
             (Regex.Concat_l
                ( Regex.Or_l (Regex.Letter_l 1, Regex.Epsilon_l),
                  Regex.Letter_l 2 )))
          [ 1; 2 ])

let test_last_letters () =
    let eq s l = Regex.IntSet.equal s (Regex.IntSet.of_list l) in
      assert (eq (Regex.last_letters Regex.Empty_l) []);
      assert (eq (Regex.last_letters Regex.Epsilon_l) []);
      assert (eq (Regex.last_letters (Regex.Letter_l 1)) [ 1 ]);
      assert (eq (Regex.last_letters (Regex.Star_l (Regex.Letter_l 2))) [ 2 ]);
      assert (
        eq
          (Regex.last_letters (Regex.Or_l (Regex.Letter_l 1, Regex.Letter_l 2)))
          [ 1; 2 ]);
      assert (
        eq
          (Regex.last_letters
             (Regex.Concat_l (Regex.Letter_l 1, Regex.Letter_l 2)))
          [ 2 ]);
      assert (
        eq
          (Regex.last_letters
             (Regex.Concat_l (Regex.Letter_l 1, Regex.Star_l (Regex.Letter_l 2))))
          [ 1; 2 ]);
      assert (
        eq
          (Regex.last_letters
             (Regex.Concat_l
                ( Regex.Letter_l 1,
                  Regex.Or_l (Regex.Letter_l 2, Regex.Epsilon_l) )))
          [ 1; 2 ])

let test_pair_factors () =
    let eq s l = Regex.PairSet.equal s (Regex.PairSet.of_list l) in
      assert (eq (Regex.pair_factors Regex.Empty_l) []);
      assert (eq (Regex.pair_factors Regex.Epsilon_l) []);
      assert (eq (Regex.pair_factors (Regex.Letter_l 0)) []);
      assert (
        eq
          (Regex.pair_factors (Regex.Or_l (Regex.Letter_l 0, Regex.Letter_l 1)))
          []);
      assert (
        eq
          (Regex.pair_factors
             (Regex.Concat_l (Regex.Letter_l 0, Regex.Letter_l 1)))
          [ (0, 1) ]);
      assert (
        eq (Regex.pair_factors (Regex.Star_l (Regex.Letter_l 0))) [ (0, 0) ]);
      assert (
        eq
          (Regex.pair_factors
             (Regex.Concat_l (Regex.Star_l (Regex.Letter_l 0), Regex.Letter_l 1)))
          [ (0, 0); (0, 1) ]);
      assert (
        eq
          (Regex.pair_factors
             (Regex.Concat_l
                ( Regex.Letter_l 0,
                  Regex.Concat_l
                    ( Regex.Or_l (Regex.Letter_l 1, Regex.Epsilon_l),
                      Regex.Letter_l 2 ) )))
          [ (0, 1); (0, 2); (1, 2) ]);
      assert (
        eq
          (Regex.pair_factors
             (Regex.Star_l
                (Regex.Or_l
                   ( Regex.Concat_l (Regex.Letter_l 0, Regex.Letter_l 1),
                     Regex.Letter_l 2 ))))
          [ (0, 1); (1, 0); (1, 2); (2, 0); (2, 2) ])

let run_tests () =
    Utils.run "test_linearise" test_linearise;
    Utils.run "test_is_empty" test_is_empty;
    Utils.run "test_eps_in" test_eps_in;
    Utils.run "test_first_letters" test_first_letters;
    Utils.run "test_last_letters" test_last_letters;
    print_endline "[SUCCESS] Regex tests passed."
