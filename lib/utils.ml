let run name f =
    try f ()
    with e ->
      Printf.eprintf "[FAIL] %s\n%!" name;
      raise e

let string_to_list (s : string) = List.init (String.length s) (String.get s)
