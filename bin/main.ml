open Cmdliner

let regex_arg =
    let doc = "Regular expression to match with." in
        Arg.(required & pos 0 (some string) None & info [] ~docv:"PATTERN" ~doc)

let input_arg =
    let doc = "Input file path (reads stdin if omitted)." in
        Arg.(value & pos 1 (some string) None & info [] ~docv:"FILE" ~doc)

let slow_arg =
    let doc = "Use backtracking instead of faster methods." in
        Arg.(value & flag & info [ "slow" ] ~doc)

let run_krep pattern file (slow : bool) =
    Printf.printf "pattern=%s file=%s\n" pattern
      (Option.value ~default:"<stdin>" file);
    Ok ()

let cmd =
    let doc =
        "Search text using a regular expression, grep like using Glushkov \
         automatons."
    in
    let info = Cmd.info "krep" ~doc in
    let term = Term.(const run_krep $ regex_arg $ input_arg $ slow_arg) in
        Cmd.v info term

let () = exit (Cmd.eval_result cmd)
