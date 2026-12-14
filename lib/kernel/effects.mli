(* effects.mli *)
type exec_spec = {
  tag : string;
  prog : string;
  args : string list;
  env : (string * string) list;
  cwd : string option;
  stdin : string option;
  stdout_to : string option;
  inputs : Artifact.t list;
  outputs : string list;
  cutoff_fn : (Artifact.t list -> Digest.t option) option;
  mem_hint_kb : int option;
  filter_out : (string -> string option) option;
  ok_codes : int list;
  check : (code:int -> stdout:string -> stderr:string -> (unit, string) result) option;
}

type _ Effect.t +=
  | Need : string -> Artifact.t Effect.t
  | Need_cutoff : string -> Artifact.t Effect.t
  | Read_file : string -> string Effect.t
  | Exec : exec_spec -> Artifact.t list Effect.t
  | Oracle : { id : string; input : string; persist : bool; fn : unit -> string } -> string Effect.t
  | Par : (unit -> 'a) list -> 'a list Effect.t

val is_volatile_env_var : string -> bool
val need : string -> Artifact.t
val need_cutoff : string -> Artifact.t
val read_file : string -> string
val input_file : ?cutoff:Digest.t -> string -> Artifact.t
val input_files : string list -> Artifact.t list
val exec :
  ?tag:string ->
  ?env:(string * string) list ->
  ?cwd:string ->
  ?stdin:string ->
  ?stdout_to:string ->
  ?inputs:Artifact.t list ->
  ?cutoff_fn:(Artifact.t list -> Digest.t option) ->
  ?mem_hint_kb:int ->
  ?filter_out:(string -> string option) ->
  ?ok_codes:int list ->
  ?check:(code:int -> stdout:string -> stderr:string -> (unit, string) result) ->
  outputs:string list ->
  string ->
  string list ->
  Artifact.t list
val exec1 :
  ?tag:string ->
  ?env:(string * string) list ->
  ?cwd:string ->
  ?stdin:string ->
  ?stdout_to:string ->
  ?inputs:Artifact.t list ->
  ?cutoff_fn:(Artifact.t list -> Digest.t option) ->
  ?mem_hint_kb:int ->
  ?filter_out:(string -> string option) ->
  ?ok_codes:int list ->
  ?check:(code:int -> stdout:string -> stderr:string -> (unit, string) result) ->
  out:string ->
  string ->
  string list ->
  Artifact.t
val exec_unit :
  ?tag:string ->
  ?env:(string * string) list ->
  ?cwd:string ->
  ?stdin:string ->
  ?inputs:Artifact.t list ->
  ?mem_hint_kb:int ->
  ?filter_out:(string -> string option) ->
  ?ok_codes:int list ->
  ?check:(code:int -> stdout:string -> stderr:string -> (unit, string) result) ->
  ?name:string ->
  string ->
  string list ->
  Artifact.t
val expect_fail :
  ?tag:string ->
  ?env:(string * string) list ->
  ?cwd:string ->
  ?stdin:string ->
  ?inputs:Artifact.t list ->
  ?mem_hint_kb:int ->
  ?filter_out:(string -> string option) ->
  ?codes:int list ->
  ?expect_any:string list ->
  ?name:string ->
  string ->
  string list ->
  Artifact.t
val oracle : ?persist:bool -> id:string -> input:string -> (unit -> string) -> string
val par : (unit -> 'a) list -> 'a list
val par_map : ('a -> 'b) -> 'a list -> 'b list
