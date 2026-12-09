open Parser
open Nfa_bit_64
open Lazy_dfa_64
open Nfa_bit_dynamic
open Lazy_dfa_dynamic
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

let process_line_bit (line : string) (f : string -> bool) : unit =
    if f line then Printf.printf "%s\n%!" line else ()

let process_bit input (f : string -> bool) : unit =
    try
      while true do
        let line = Stdlib.input_line input in
          process_line_bit line f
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
              let cache = Lazy_dfa_64.b64_cache_create 100000 in
              let aut = Nfa_bit_64.bit_64_glushkov re letters_c in
                process_bit open_file
                  (Lazy_dfa_64.bit_64_delta_hat_star_lazy aut cache);
                Ok ())
            else
              let cache = Lazy_dfa_dynamic.bdynamic_cache_create 60000 in
              let aut = Nfa_bit_dynamic.bit_dynamic_glushkov re letters_c in
                process_bit open_file
                  (Lazy_dfa_dynamic.bit_dynamic_delta_hat_star_lazy letters_c
                     aut cache);
                Ok ()
            end
          else begin
            let aut = Nfa_slow.glushkov re letters_c in
              process_slow open_file Nfa_slow.delta_hat_star aut;
              Ok ()
          end
      end
    with Parsing_Error -> Error "[ERROR] Invalid regex."
