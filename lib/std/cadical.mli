open Ravel_kernel

type status = Sat | Unsat | Unknown of int

val dimacs : num_vars:int -> int list list -> string
val write_dimacs : path:string -> num_vars:int -> int list list -> unit
val extract_model : string -> int list

val resolve_cadical : Env.t -> string -> string

val solve :
  ?env:Env.t ->
  ?cadical:string ->
  ?flags:string list ->
  string ->
  status * string * string

val prove_unsat :
  ?env:Env.t ->
  ?cadical:string ->
  ?binary:bool ->
  ?flags:string list ->
  ?mem_hint_kb:int ->
  ?deps:Artifact.t list ->
  out_lrat:string ->
  string ->
  Artifact.t

val prove_unsat_cnf :
  ?env:Env.t ->
  ?cadical:string ->
  ?binary:bool ->
  ?flags:string list ->
  ?mem_hint_kb:int ->
  ?deps:Artifact.t list ->
  out_cnf:string ->
  out_lrat:string ->
  string ->
  Artifact.t

val prove_clauses :
  ?env:Env.t ->
  ?cadical:string ->
  ?binary:bool ->
  ?flags:string list ->
  ?mem_hint_kb:int ->
  ?deps:Artifact.t list ->
  ?num_vars:int ->
  out_cnf:string ->
  out_lrat:string ->
  int list list ->
  Artifact.t

val init : unit -> unit

val doctor_check :
  ok_tag:string ->
  warn_tag:string ->
  run_capture:(string -> string option) ->
  unit ->
  unit
