open Ravel_kernel

val parse_makefile_deps : string -> (string * string list) list

val dep_scan :
  ?env:Env.t -> ?cc:string -> ?cflags:string list -> string -> string list

val obj_path : obj_dir:string -> string -> string

val compile :
  ?env:Env.t ->
  ?cc:string ->
  ?cflags:string list ->
  ?tag:string ->
  ?mem_hint_kb:int ->
  ?deps:Artifact.t list ->
  out:string ->
  string ->
  Artifact.t

val compile_many :
  ?env:Env.t ->
  ?cc:string ->
  ?cflags:string list ->
  ?tag:string ->
  ?mem_hint_kb:int ->
  ?deps:Artifact.t list ->
  obj_dir:string ->
  string list ->
  Artifact.t list

val register_tree :
  ?rule_prefix:string ->
  ?env:Env.t ->
  ?cc:string ->
  ?cflags:string list ->
  ?tag:string ->
  ?mem_hint_kb:int ->
  ?deps:Artifact.t list ->
  obj_dir:string ->
  Sched.registry ->
  string list ->
  unit

val archive :
  ?env:Env.t -> ?ar:string -> ?tag:string -> out:string -> Artifact.t list -> Artifact.t

val link :
  ?env:Env.t ->
  ?cc:string ->
  ?ldflags:string list ->
  ?tag:string ->
  ?strip:bool ->
  ?mem_hint_kb:int ->
  ?inputs:Artifact.t list ->
  out:string ->
  Artifact.t list ->
  Artifact.t
