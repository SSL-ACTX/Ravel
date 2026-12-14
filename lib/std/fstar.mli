open Ravel_kernel

val parse_dep_full : string -> (string * string list) list
val suppress_krml_warnings : string -> string option
val inc_flags : string list -> string list

val expand_include : ?env:Env.t -> ?fstar:string -> string list -> string list

val dep_full :
  ?env:Env.t ->
  ?fstar:string ->
  ?includes:string list ->
  ?cache_dir:string ->
  ?flags:string list ->
  string ->
  (string * string list) list

val dep_full_many :
  ?env:Env.t ->
  ?fstar:string ->
  ?includes:string list ->
  ?cache_dir:string ->
  ?flags:string list ->
  string list ->
  (string * string list) list

val check :
  ?env:Env.t ->
  ?fstar:string ->
  ?includes:string list ->
  ?cache_dir:string ->
  ?warn_error:string ->
  ?flags:string list ->
  ?query_stats:bool ->
  ?mem_hint_kb:int ->
  ?deps:Artifact.t list ->
  out:string ->
  string ->
  Artifact.t

val register_tree :
  ?rule_prefix:string ->
  ?env:Env.t ->
  ?fstar:string ->
  ?includes:string list ->
  ?cache_dir:string ->
  ?warn_error:string ->
  ?already_cached:string list ->
  ?perma_dir:string ->
  ?perma:string list ->
  ?flags:string list ->
  ?mem_hint_kb:int ->
  Sched.registry ->
  string list ->
  unit

val extract_ocaml :
  ?env:Env.t ->
  ?fstar:string ->
  ?includes:string list ->
  ?cache_dir:string ->
  ?warn_error:string ->
  ?flags:string list ->
  ?inputs:Artifact.t list ->
  ?entries:string list ->
  ?out_file:string ->
  out_dir:string ->
  string ->
  Artifact.t

val extract_krml :
  ?env:Env.t ->
  ?fstar:string ->
  ?includes:string list ->
  ?cache_dir:string ->
  ?warn_error:string ->
  ?flags:string list ->
  ?inputs:Artifact.t list ->
  ?out_file:string ->
  out_dir:string ->
  string ->
  Artifact.t

val krml_emit_c :
  ?env:Env.t ->
  ?krml:string ->
  ?flags:string list ->
  ?filter_out:(string -> string option) ->
  ?inputs:Artifact.t list ->
  out_dir:string ->
  Artifact.t ->
  Artifact.t

val krml_include_dirs : ?env:Env.t -> ?krml:string -> unit -> string list

val extract_c :
  ?env:Env.t ->
  ?fstar:string ->
  ?krml:string ->
  ?includes:string list ->
  ?cache_dir:string ->
  ?warn_error:string ->
  ?flags:string list ->
  ?krml_flags:string list ->
  ?filter_out:(string -> string option) ->
  ?inputs:Artifact.t list ->
  ?out_file:string ->
  out_dir:string ->
  string ->
  Artifact.t

val locate_lib : ?env:Env.t -> ?fstar:string -> unit -> string

val locate_file :
  ?env:Env.t ->
  ?fstar:string ->
  ?includes:string list ->
  ?flags:string list ->
  string ->
  string option

val runtime_app_dir : ?env:Env.t -> ?fstar:string -> unit -> string

val env : ?id:string -> ?fstar:string -> ?base:Env.t -> unit -> Env.t

val build_ocaml_exe :
  ?env:Env.t ->
  ?fstar:string ->
  ?includes:string list ->
  ?cache_dir:string ->
  ?warn_error:string ->
  ?flags:string list ->
  ?ocaml_flags:string list ->
  ?packages:string list ->
  ?entries:string list ->
  ?build_dir:string ->
  ?runtime_dir:string ->
  ?out_file:string ->
  ?strip:bool ->
  roots:string list ->
  out:string ->
  string ->
  Artifact.t

val build_app_runtime :
  ?env:Env.t ->
  ?fstar:string ->
  ?packages:string list ->
  ?out_dir:string ->
  unit ->
  Artifact.t list

val init : unit -> unit
val parse_query_stats : string -> Trace.query_stat list

type query_entry = {
  q_module : string;
  q_rule_key : string;
  q_stat : Trace.query_stat;
  q_base_ms : int option;
  q_pct_ms : float option;
}

type queries_report = {
  target : string;
  total_queries : int;
  total_z3_ms : int;
  queries : query_entry list;
  has_baseline : bool;
}

val perf_queries : ?state_dir:string -> ?filter:string -> ?sort:[ `Time | `Rlimit ] -> string -> queries_report

type decl_timing = {
  decl_name : string;
  decl_ms : int;
}

type phase_stat = {
  phase_key : string;
  phase_calls : int;
  phase_tree_ms : int;
  phase_point_ms : int;
  phase_exn_ms : int;
}

type profile_report = {
  prof_file : string;
  prof_total_ms : int;
  decls : decl_timing list;
  phases : phase_stat list;
}

val parse_timing : string -> decl_timing list
val parse_stats : string -> phase_stat list
val profile :
  ?config:Sched.config ->
  ?on_event:(Sched.event -> unit) ->
  Sched.registry ->
  target:string ->
  query:string ->
  profile_report

type quake_run = {
  q_seed : int;
  q_passed : bool;
  q_exit_code : int;
  q_duration_ms : int;
  q_peak_rss_kb : int;
  q_max_rlimit_pct : float;
  q_z3_ms : int;
  q_error : string;
}

type quake_report = {
  quake_file : string;
  quake_runs : quake_run list;
  quake_passed : int;
  quake_total : int;
  quake_wall_ms : int;
}

val quake :
  ?config:Sched.config ->
  ?runs:int ->
  ?start_seed:int ->
  ?on_event:(Sched.event -> unit) ->
  ?on_run:(quake_run -> unit) ->
  Sched.registry ->
  target:string ->
  query:string ->
  quake_report

val doctor_check : ok_tag:string -> warn_tag:string -> run_capture:(string -> string option) -> unit -> unit
