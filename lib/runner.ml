open Parser
open Nfa
open Utils

let process_line (line : string) (f : nfa -> char list -> bool) (aut : nfa) :
    unit =
    if f aut (Utils.string_to_list line) then Printf.printf "%s\n%!" line
    else ()

let process input (f : nfa -> char list -> bool) (aut : nfa) : unit =
    try
      while true do
        let line = Stdlib.input_line input in
            process_line line f aut
      done
    with End_of_file -> ()

let run_krep pattern file (slow : bool) (rpn : bool) =
    try
      begin
        let re, letters_c =
            begin if not rpn then Parser.parse_infix pattern
            else Parser.parse_rpn pattern
            end
        in
        let aut = Nfa.glushkov re letters_c in
        let open_file =
            match file with None -> Stdlib.stdin | Some s -> Stdlib.open_in s
        in
            if not slow then begin
              print_endline
                "Fast methods are not implemented yet... try to use --slow.";
              Ok ()
            end
            else begin
              process open_file Nfa.delta_hat_star aut;
              Ok ()
            end
      end
    with Parsing_Error -> Error "[ERROR] Invalid regex."
