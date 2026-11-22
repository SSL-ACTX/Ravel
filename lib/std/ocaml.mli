open Ravel_kernel

val ocamlfind_query : ?env:Env.t -> string -> string
val parse_ocamldep : string -> (string * string list) list

val dep_scan :
  ?env:Env.t ->
  ?ocamldep:string ->
  ?flags:string list ->
  string list ->
  (string * string list) list

val menhir : ?env:Env.t -> ?flags:string list -> out_dir:string -> string -> Artifact.t list
val ocamllex : ?env:Env.t -> out:string -> string -> Artifact.t

val compile_cmi :
  ?env:Env.t ->
  ?packages:string list ->
  ?includes:string list ->
  ?flags:string list ->
  ?inputs:Artifact.t list ->
  out:string ->
  string ->
  Artifact.t

val compile_opt :
  ?env:Env.t ->
  ?packages:string list ->
  ?includes:string list ->
  ?flags:string list ->
  ?inputs:Artifact.t list ->
  out:string ->
  string ->
  Artifact.t

val register_tree :
  ?rule_prefix:string ->
  ?env:Env.t ->
  ?packages:string list ->
  ?includes:string list ->
  ?flags:string list ->
  ?out_dir:string ->
  Sched.registry ->
  string list ->
  unit

val link_opt :
  ?env:Env.t ->
  ?packages:string list ->
  ?includes:string list ->
  ?flags:string list ->
  ?inputs:Artifact.t list ->
  ?strip:bool ->
  out:string ->
  Artifact.t list ->
  Artifact.t

val archive_cmxa :
  ?env:Env.t -> ?flags:string list -> out:string -> Artifact.t list -> Artifact.t
