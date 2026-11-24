
val files_of_root: 
  < Cap.readdir; .. > ->
  filter_file:(Fpath.t -> bool) ->
  Lang.t -> Fpath.t (* the root *) -> Fpath.t list
