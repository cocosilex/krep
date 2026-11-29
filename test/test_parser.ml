open Krep

let test_parse_rpn () =
    assert (Parser.parse "" = (Regex.Epsilon, 0));
    assert (Parser.parse "a" = (Regex.Letter 'a', 1));
    assert (Parser.parse "." = (Regex.Any_letter, 1));
    assert (
      Parser.parse "ab@" = (Regex.Concat (Regex.Letter 'a', Regex.Letter 'b'), 2));
    assert (
      Parser.parse "ab|" = (Regex.Or (Regex.Letter 'a', Regex.Letter 'b'), 2));
    assert (
      Parser.parse "ab@c|*"
      = ( Regex.Star
            (Regex.Or
               ( Regex.Concat (Regex.Letter 'a', Regex.Letter 'b'),
                 Regex.Letter 'c' )),
          3 ));
    assert (Parser.parse "a?" = (Regex.Or (Regex.Letter 'a', Regex.Epsilon), 1));
    assert (
      Parser.parse "a?*"
      = (Regex.Star (Regex.Or (Regex.Letter 'a', Regex.Epsilon)), 1));
    assert (
      Parser.parse "ab@c@"
      = ( Regex.Concat
            (Regex.Concat (Regex.Letter 'a', Regex.Letter 'b'), Regex.Letter 'c'),
          3 ));
    assert (
      Parser.parse "abc@@"
      = ( Regex.Concat
            (Regex.Letter 'a', Regex.Concat (Regex.Letter 'b', Regex.Letter 'c')),
          3 ));
    assert (
      Parser.parse "ab|c@"
      = ( Regex.Concat
            (Regex.Or (Regex.Letter 'a', Regex.Letter 'b'), Regex.Letter 'c'),
          3 ));
    assert (
      Parser.parse "abc@|"
      = ( Regex.Or
            (Regex.Letter 'a', Regex.Concat (Regex.Letter 'b', Regex.Letter 'c')),
          3 ));
    assert (
      Parser.parse "a*b?@"
      = ( Regex.Concat
            ( Regex.Star (Regex.Letter 'a'),
              Regex.Or (Regex.Letter 'b', Regex.Epsilon) ),
          2 ));
    assert (
      Parser.parse ".*a@b@a@.*@"
      = ( Regex.Concat
            ( Regex.Concat
                ( Regex.Concat
                    ( Regex.Concat
                        (Regex.Star Regex.Any_letter, Regex.Letter 'a'),
                      Regex.Letter 'b' ),
                  Regex.Letter 'a' ),
              Regex.Star Regex.Any_letter ),
          5 ))

let run_tests () =
    Utils.run "test_parse_rpn" test_parse_rpn;
    print_endline "[SUCCESS] Parser tests passed."
