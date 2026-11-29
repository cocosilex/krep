open Regex

exception Parsing_Error

val parse_rpn : string -> regex * int
val parse_infix : string -> regex * int
