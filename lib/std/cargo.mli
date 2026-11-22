open Ravel_kernel

val sources : ?manifest:string -> string -> Artifact.t list

val build :
  ?env:Env.t ->
  ?cargo:string ->
  ?release:bool ->
  ?manifest:string ->
  ?target:string ->
  ?flags:string list ->
  ?mem_hint_kb:int ->
  ?deps:Artifact.t list ->
  bin:string ->
  out:string ->
  string ->
  Artifact.t

val test :
  ?env:Env.t ->
  ?cargo:string ->
  ?manifest:string ->
  ?flags:string list ->
  ?mem_hint_kb:int ->
  ?deps:Artifact.t list ->
  string ->
  Artifact.t
