open Cmdliner
open Krep

let regex_arg =
    let doc = "Regular expression to match with." in
      Arg.(required & pos 0 (some string) None & info [] ~docv:"PATTERN" ~doc)

let input_arg =
    let doc = "Input file path (reads stdin if omitted)." in
      Arg.(value & pos 1 (some string) None & info [] ~docv:"FILE" ~doc)

let slow_arg =
    let doc = "Use regular graph exploration instead of faster methods." in
      Arg.(value & flag & info [ "slow" ] ~doc)

let rpn_arg =
    let doc = "Use reverse polish notation instead of infix notation." in
      Arg.(value & flag & info [ "rpn"; "reverse-polish-notation" ] ~doc)

let rec_arg =
    let doc = "Allow for recursive directory traversal." in
      Arg.(value & flag & info [ "r"; "recursive" ] ~doc)

let cmd =
    let doc =
        "Search text using a regular expression, grep like using Glushkov \
         automatons."
    in
    let info = Cmd.info "krep" ~doc in
    let term =
        Term.(
          const Krep.Runner.run_krep $ regex_arg $ input_arg $ slow_arg
          $ rpn_arg $ rec_arg)
    in
      Cmd.v info term

let () = exit (Cmd.eval_result cmd)
