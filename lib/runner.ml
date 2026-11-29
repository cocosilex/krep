open Parser
open Nfa_bit
open Nfa_slow
open Utils

let process_line_slow (line : string) (f : nfa -> char list -> bool) (aut : nfa)
    : unit =
    if f aut (Utils.string_to_list line) then Printf.printf "%s\n%!" line
    else ()

let process_slow input (f : nfa -> char list -> bool) (aut : nfa) : unit =
    try
      while true do
        let line = Stdlib.input_line input in
            process_line_slow line f aut
      done
    with End_of_file -> ()

let process_line_bitwise (line : string) (f : bit_nfa -> char list -> bool)
    (aut : bit_nfa) : unit =
    if f aut (Utils.string_to_list line) then Printf.printf "%s\n%!" line
    else ()

let process_bitwise input (f : bit_nfa -> char list -> bool) (aut : bit_nfa) :
    unit =
    try
      while true do
        let line = Stdlib.input_line input in
            process_line_bitwise line f aut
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
        let open_file =
            match file with None -> Stdlib.stdin | Some s -> Stdlib.open_in s
        in
            if not slow then
              begin if letters_c > 62 then (
                print_endline "Too many letters: not yet implemented.";
                Ok ())
              else
                let aut = Nfa_bit.bit_glushkov re letters_c in
                    process_bitwise open_file Nfa_bit.bit_delta_hat_star aut;
                    Ok ()
              end
            else begin
              let aut = Nfa_slow.glushkov re letters_c in
                  process_slow open_file Nfa_slow.delta_hat_star aut;
                  Ok ()
            end
      end
    with Parsing_Error -> Error "[ERROR] Invalid regex."
