let () =
    Test_parser.run_tests ();
    Test_regex.run_tests ();
    print_endline "[SUCCESS] All tests suites completed successfully."
