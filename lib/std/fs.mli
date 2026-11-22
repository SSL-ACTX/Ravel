open Ravel_kernel

val mkdir_p : string -> unit
val write_file : string -> string -> unit

val read_lines :
  ?trim:bool ->
  ?skip_empty:bool ->
  ?skip_comments:bool ->
  string ->
  string list

val glob :
  ?recursive:bool ->
  ?ext:string ->
  ?exts:string list ->
  ?exclude:string list ->
  string ->
  string list

val subdirs : ?exclude:string list -> string -> string list

val glob_inputs :
  ?recursive:bool ->
  ?ext:string ->
  ?exts:string list ->
  ?exclude:string list ->
  string ->
  Artifact.t list
