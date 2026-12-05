(* Never fails: any file is a list of lines, the lines a Makefile
 * parser does not understand being of kind Other. *)
val parse :
  Fpath.t -> (AST_makefile.program, Token_makefile.token) Parsing_result.t
