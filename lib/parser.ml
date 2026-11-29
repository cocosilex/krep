open Regex

exception Parsing_Error

(* Postfix (reverse polish notation) regex parser *)
let parse_rpn (input : string) : regex * int =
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
            let res = Stack.pop s in
                if not (Stack.is_empty s) then raise Parsing_Error;
                (res, !l_c)
          with Stack.Empty -> raise Parsing_Error
          end

(* Infix parsing *)

type token =
    | TChar of char
    | TAny
    | TConcat
    | TOr
    | TStar
    | TOpt
    | TLParen
    | TRParen

let prec (t : token) : int =
    match t with TStar -> 3 | TConcat -> 2 | TOr -> 1 | _ -> 0

let can_end (t : token) : bool =
    match t with TChar _ | TAny | TStar | TRParen -> true | _ -> false

let can_begin (t : token) : bool =
    match t with TChar _ | TAny | TLParen -> true | _ -> false

let lexer (input : string) : token list =
    let tokens = ref [] in
    let n = String.length input in
    let prev = ref None in
    let escaped = ref false in
    let emit tok =
        begin match !prev with
        | Some p when can_end p && can_begin tok ->
            (* Prevents from putting Concat between '(' and 'a' for instance *)
            tokens := TConcat :: !tokens
        | _ -> ()
        end;
        tokens := tok :: !tokens;
        prev := Some tok
    in
        for i = 0 to n - 1 do
          let ch = input.[i] in
              if !escaped then begin
                escaped := false;
                emit (TChar ch)
              end
              else
                match input.[i] with
                | '\\' -> escaped := true
                | '.' -> emit TAny
                | '|' -> emit TOr
                | '*' -> emit TStar
                | '(' -> emit TLParen
                | ')' -> emit TRParen
                | c -> emit (TChar c)
        done;
        List.rev !tokens

(* Take the last operator on the stack and use it on the output ast stack *)
let apply_top ops asts =
    match Stack.pop ops with
    | TStar ->
        let e = Stack.pop asts in
            Stack.push (Star e) asts
    | TOpt ->
        let e = Stack.pop asts in
            Stack.push (Or (e, Epsilon)) asts
    | TConcat ->
        let e1 = Stack.pop asts in
        let e2 = Stack.pop asts in
            Stack.push (Concat (e2, e1)) asts
    | TOr ->
        let e1 = Stack.pop asts in
        let e2 = Stack.pop asts in
            Stack.push (Or (e2, e1)) asts
    | _ -> raise Parsing_Error

(* Shunting-Yard algorithm *)
let parse_token_list (input : token list) : regex * int =
    let ops = Stack.create () in
    let asts = Stack.create () in
    let l_c = ref 0 in
    let n = List.length input in
        if n = 0 then (Epsilon, 0)
        else
          let read_token tok =
              match tok with
              | TChar c ->
                  incr l_c;
                  Stack.push (Letter c) asts
              | TAny ->
                  incr l_c;
                  Stack.push Any_letter asts
              | TLParen -> Stack.push TLParen ops
              | TRParen ->
                  while Stack.top ops <> TLParen do
                    apply_top ops asts
                  done;
                  Stack.drop ops (* discard the lasting TLParen *)
              | (TStar | TOpt | TConcat | TOr) as op ->
                  while
                    (not (Stack.is_empty ops))
                    && Stack.top ops <> TLParen
                    && prec (Stack.top ops) >= prec op
                  do
                    apply_top ops asts
                  done;
                  Stack.push op ops
          in
              try
                List.iter read_token input;
                while not (Stack.is_empty ops) do
                  apply_top ops asts
                done;
                let res = Stack.pop asts in
                    if not (Stack.is_empty asts) then raise Parsing_Error;
                    (res, !l_c)
              with Stack.Empty -> raise Parsing_Error

let parse_infix (input : string) : regex * int =
    input |> lexer |> parse_token_list
