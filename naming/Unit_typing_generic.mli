val tests :
  < Cap.readdir; .. > -> (Fpath.t -> AST_generic.program) -> (Lang.t -> string -> 'a) -> Testo.t list
