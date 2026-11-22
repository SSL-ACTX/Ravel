open Ravel_kernel

val parse_coqdep : string -> (string * string list) list

val coqdep :
  ?env:Env.t ->
  ?coqdep_bin:string ->
  ?flags:string list ->
  string list ->
  (string * string list) list

val compile :
  ?env:Env.t ->
  ?rocq:string ->
  ?flags:string list ->
  ?inputs:Artifact.t list ->
  ?mem_hint_kb:int ->
  out:string ->
  string ->
  Artifact.t
