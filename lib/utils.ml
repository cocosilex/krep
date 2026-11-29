let run name f =
    try f ()
    with e ->
      Printf.eprintf "[FAIL] %s\n%!" name;
      raise e

let array_or (a1 : bool array) (a2 : bool array) : unit =
    let n = Array.length a1 in
        assert (n = Array.length a2);
        for i = 0 to n - 1 do
          if a1.(i) then a2.(i) <- true
        done

exception Found

let array_intersect (a1 : bool array) (a2 : bool array) : bool =
    let n = Array.length a1 in
        assert (n = Array.length a2);
        try
          for i = 0 to n - 1 do
            if a1.(i) && a2.(i) then raise Found
          done;
          false
        with Found -> true

let rec insert_list_in_array (a : bool array) (l : int list) : unit =
    match l with
    | [] -> ()
    | h :: t ->
        a.(h) <- true;
        insert_list_in_array a t

let string_to_list (s : string) = List.init (String.length s) (String.get s)
