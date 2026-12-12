open Parser
open Nfa_bit_64
open Lazy_dfa_64
open Nfa_bit_dynamic
open Lazy_dfa_dynamic
open Nfa_slow
open Utils
open Read_file

let run_krep pattern file (slow : bool) (rpn : bool) (recursive : bool) =
    try
      let re, letters_c =
          if not rpn then Parser.parse_infix pattern
          else Parser.parse_rpn pattern
      in
      let f =
          if not slow then
            if letters_c < 62 then
              let cache = Lazy_dfa_64.b64_cache_create in
              let aut = Nfa_bit_64.bit_64_glushkov re letters_c in
                Lazy_dfa_64.bit_64_delta_hat_star_lazy aut cache
            else
              let cache = Lazy_dfa_dynamic.bdynamic_cache_create 60000 in
              let aut = Nfa_bit_dynamic.bit_dynamic_glushkov re letters_c in
                Lazy_dfa_dynamic.bit_dynamic_delta_hat_star_lazy letters_c aut
                  cache
          else
            let aut = Nfa_slow.glushkov re letters_c in
              fun line ->
                Nfa_slow.delta_hat_star aut (Utils.string_to_list line)
      in
        begin match (file, recursive) with
        | None, false -> Read_file.process Stdlib.stdin f
        | None, true -> Read_file.process_rec "." f
        | Some path, true -> Read_file.process_rec path f
        | Some path, false ->
            let ic = Stdlib.open_in path in
              Fun.protect
                ~finally:(fun () -> Stdlib.close_in_noerr ic)
                (fun () -> Read_file.process ic f)
        end;
        Ok ()
    with
    | Parsing_Error -> Error "[ERROR] Invalid regex."
    | Sys_error msg -> Error ("[ERROR] " ^ msg)
