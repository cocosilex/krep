val process :
  ?prefix:string -> ?is_binary:bool -> in_channel -> (string -> bool) -> unit

val process_rec : string -> (string -> bool) -> unit
