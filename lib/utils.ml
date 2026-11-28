let run name f =
  try f ()
  with e ->
    Printf.eprintf "[FAIL] %s\n%!" name;
    raise e
