open Regex

exception Parsing_Error
val parse : string -> (regex * int)
