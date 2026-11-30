open Parser
open Nfa_bit_64
open Nfa_bit_dynamic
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

let process_line_bit_64 (line : string) (f : bit_64_nfa -> string -> bool)
    (aut : bit_64_nfa) : unit =
    if f aut line then Printf.printf "%s\n%!" line else ()

let process_bit_64 input (f : bit_64_nfa -> string -> bool) (aut : bit_64_nfa) :
    unit =
    try
      while true do
        let line = Stdlib.input_line input in
            process_line_bit_64 line f aut
      done
    with End_of_file -> ()

let process_line_bit_dynamic (line : string)
    (f : bit_dynamic_nfa -> string -> bool) (aut : bit_dynamic_nfa) : unit =
    if f aut line then Printf.printf "%s\n%!" line else ()

let process_bit_dynamic input (f : bit_dynamic_nfa -> string -> bool)
    (aut : bit_dynamic_nfa) : unit =
    try
      while true do
        let line = Stdlib.input_line input in
            process_line_bit_dynamic line f aut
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
              begin if letters_c < 62 then (
                let aut = Nfa_bit_64.bit_64_glushkov re letters_c in
                    process_bit_64 open_file Nfa_bit_64.bit_64_delta_hat_star
                      aut;
                    Ok ())
              else
                let aut = Nfa_bit_dynamic.bit_dynamic_glushkov re letters_c in
                    process_bit_dynamic open_file
                      (Nfa_bit_dynamic.bit_dynamic_delta_hat_star letters_c)
                      aut;
                    Ok ()
              end
            else begin
              let aut = Nfa_slow.glushkov re letters_c in
                  process_slow open_file Nfa_slow.delta_hat_star aut;
                  Ok ()
            end
      end
    with Parsing_Error -> Error "[ERROR] Invalid regex."
