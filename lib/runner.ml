open Parser
open Nfa_bit_64
open Lazy_dfa_64
open Nfa_bit_dynamic
open Lazy_dfa_dynamic
open Nfa_slow
open Utils

let process_line ?prefix (line : string) (f : string -> bool) : unit =
    if f line then
      match prefix with
      | None -> Printf.printf "%s\n%!" line
      | Some path -> Printf.printf "%s:%s\n%!" path line

let process ?prefix input (f : string -> bool) : unit =
    try
      while true do
        let line = Stdlib.input_line input in
          process_line ?prefix line f
      done
    with End_of_file -> ()

let rec process_rec (path : string) (f : string -> bool) : unit =
    if Sys.is_directory path then
      Sys.readdir path
      |> Array.iter (fun entry -> process_rec (Filename.concat path entry) f)
    else
      let ic = Stdlib.open_in path in
        Fun.protect
          ~finally:(fun () -> Stdlib.close_in_noerr ic)
          (fun () -> process ~prefix:path ic f)

let run_krep pattern file (slow : bool) (rpn : bool) (recursive : bool) =
    try
      let re, letters_c =
          if not rpn then Parser.parse_infix pattern
          else Parser.parse_rpn pattern
      in
      let f =
          if not slow then
            if letters_c < 62 then
              let cache = Lazy_dfa_64.b64_cache_create 100000 in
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
        | None, false -> process Stdlib.stdin f
        | None, true -> process_rec "." f
        | Some path, true -> process_rec path f
        | Some path, false ->
            let ic = Stdlib.open_in path in
              Fun.protect
                ~finally:(fun () -> Stdlib.close_in_noerr ic)
                (fun () -> process ic f)
        end;
        Ok ()
    with
    | Parsing_Error -> Error "[ERROR] Invalid regex."
    | Sys_error msg -> Error ("[ERROR] " ^ msg)
