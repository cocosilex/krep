type ndfa = {
  state_c : int ;
  letters_c : int ;
  initials : int list ;
  finals : bool array ;
  delta : int list array array
}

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
