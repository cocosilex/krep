open Regex

exception Parsing_Error

let parse (input : string) : regex * int =
    let s = Stack.create () in
    let n = String.length input in
    let l_c = ref 0 in
        if n = 0 then (Epsilon, 0)
        else
          begin try
            for i = 0 to n - 1 do
              match String.get input i with
              | '*' ->
                  let e1 = Stack.pop s in
                      Stack.push (Star e1) s
              | '?' ->
                  let e1 = Stack.pop s in
                      Stack.push (Or (e1, Epsilon)) s
              | '@' ->
                  let e1 = Stack.pop s in
                  let e2 = Stack.pop s in
                      Stack.push (Concat (e2, e1)) s
              | '|' ->
                  let e1 = Stack.pop s in
                  let e2 = Stack.pop s in
                      Stack.push (Or (e2, e1)) s
              | '.' ->
                  incr l_c;
                  Stack.push Any_letter s
              | c ->
                  incr l_c;
                  Stack.push (Letter c) s
            done;
            (Stack.pop s, !l_c)
          with Stack.Empty -> raise Parsing_Error
          end
