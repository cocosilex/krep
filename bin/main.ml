type regex =
  | Letter of char
  | Concat of regex * regex
  | Or of regex * regex
  | Star of regex
  | Opt of regex
  | Any
  | Epsilon
  | Empty

let parse (input : string) : regex =
  let s = Stack.create () in
  let n = String.length input in
  let exception Parsing in
  if n = 0 then Epsilon else begin
    try 
      for i = 0 to n - 1 do
        match String.get input i with
        | '*' ->
          let e1 = Stack.pop s in
          Stack.push (Star e1) s
        | '?' ->
          let e1 = Stack.pop s in
          Stack.push (Opt e1) s
        | '@' ->
          let e1 = Stack.pop s in
          let e2 = Stack.pop s in
          Stack.push (Concat (e2, e1)) s
        | '|' ->
          let e1 = Stack.pop s in
          let e2 = Stack.pop s in
          Stack.push (Or (e2, e1)) s
        | '.' ->
          Stack.push Any s
        | c ->
          Stack.push (Letter c) s
      done;
      Stack.pop s
    with
    | Stack.Empty -> raise Parsing
  end

let process_line line =
  Printf.printf "%s\n%!" line

let process input =
  try
    while true do
      let line = Stdlib.input_line input in
      process_line line
    done
  with End_of_file -> ()

let main () =
  (* Check that regex is in the first arg, else fail with code 1 *)
  let argc = Array.length Sys.argv in
  if argc < 2 || argc > 3 then begin
    Printf.printf "Usage : %s regex [file]\n%!" Sys.argv.(0);
    exit 1
  end;
  (* If there is a second arg try to read that file, else stop *)
  let input =
    if (argc = 3) then begin
      Stdlib.open_in Sys.argv.(2)
    end else
      Stdlib.stdin
  in
  Printf.printf
    "* Regexp you entered is '%s'\n* Reading from %s\n\n%!"
    Sys.argv.(1)
    (if argc = 3 then Sys.argv.(2) else "stdin");
  process input;
  if argc = 3 then Stdlib.close_in input

let () = main ()
