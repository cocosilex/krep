let is_binary_line (line : string) : bool = String.contains line '\x00'

let has_binary_head (path : string) (max_lines : int) : bool =
    let ic = Stdlib.open_in path in
      Fun.protect
        ~finally:(fun () -> Stdlib.close_in_noerr ic)
        (fun () ->
          let rec check n =
              if n <= 0 then false
              else
                try
                  let line = Stdlib.input_line ic in
                    if is_binary_line line then true else check (n - 1)
                with End_of_file -> false
          in
            check max_lines)

let emit_line ?prefix (line : string) : unit =
    match prefix with
    | None -> Printf.printf "%s\n" line
    | Some path -> Printf.printf "%s:%s\n" path line

let process ?prefix ?(is_binary = false) input (f : string -> bool) : unit =
    let matched = ref false in
    let exception Binay_Match in
    try
      while true do
        let line = Stdlib.input_line input in
          if f line then begin
            matched := true;
            if is_binary then begin
              emit_line ?prefix " matches but is binay.";
              raise Binay_Match
            end
            else emit_line ?prefix line
          end
      done
    with
    | End_of_file -> if !matched then Printf.printf "%!"
    | Binay_Match -> Printf.printf "%!"

let rec process_rec (path : string) (f : string -> bool) : unit =
    try
      if not (Sys.file_exists path) then ()
      else if Sys.is_directory path then
        Sys.readdir path
        |> Array.iter (fun entry -> process_rec (Filename.concat path entry) f)
      else
        let is_binary = has_binary_head path 10 in
        let ic = Stdlib.open_in path in
          Fun.protect
            ~finally:(fun () -> Stdlib.close_in_noerr ic)
            (fun () -> process ~prefix:path ~is_binary ic f)
    with Sys_error msg -> emit_line ?prefix:(Some path) (" " ^ msg)
