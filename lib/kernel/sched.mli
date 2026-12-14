exception Cyclic_dependency of string list
exception Build_aborted
exception Missing_rule of string
exception Exec_failed of { prog : string; args : string list; code : int; stderr : string }
exception Exec_signaled of { prog : string; signal : int; stderr : string }
exception Write_conflict of { path : string; prev_owner : string; prev_hash : Digest.t; new_owner : string; new_hash : Digest.t }

type registry

val create_registry : unit -> registry
val add_rule : registry -> string -> (unit -> Artifact.t) -> unit
val add_phony : registry -> string -> string list -> unit

type test_entry = {
  test_name : string;
  test_key : string;
  test_tags : string list;
}

val add_test : registry -> ?tags:string list -> string -> (unit -> Artifact.t) -> unit
val list_tests : registry -> test_entry list

type trust_allow_rule = {
  allow_file : string;
  allow_kind : string option;
  allow_line : int option;
  reason : string;
}

val allow_trust : registry -> ?kind:string -> ?line:int -> reason:string -> string -> unit
val trust_allowlist : registry -> trust_allow_rule list
val add_matcher : registry -> (string -> (unit -> Artifact.t) option) -> unit
val add_oracle : registry -> string -> (string -> string) -> unit
val set_tag_limit : registry -> string -> int -> unit
val resolve_rule_opt : registry -> string -> (unit -> Artifact.t) option
val list_rules : registry -> string list
val compute_exec_key : Effects.exec_spec -> Digest.t
val is_volatile_env_var : string -> bool

type config = {
  state_dir : string;
  mem : Mem.config;
}

val default_config : ?state_dir:string -> unit -> config

type event =
  | Rule_cached of string
  | Rule_done of { key : string; cached : bool; duration_ms : int }
  | Exec_started of { tag : string; prog : string; outputs : string list; predicted_kb : int }
  | Exec_finished of { tag : string; prog : string; outputs : string list; duration_ms : int; peak_rss_kb : int }
  | Exec_cached of { tag : string; outputs : string list }
  | Exec_output of { tag : string; outputs : string list; stdout : string; stderr : string }
  | Exec_failed_ev of { tag : string; prog : string; code : int }
  | Tick of { running : (string * string list * float) list; queued : int; mem_avail_kb : int }
  | Trace_event of { kind : string; key : string; detail : string }

type run_result = {
  artifact : Artifact.t;
  deps_by_rule : (string, Trace.dep_obs list) Hashtbl.t;
  cache_hits : int;
  execs_run : int;
}

val run : ?config:config -> ?shared_dir:string option -> ?force_tags:string list -> ?force:bool -> ?force_targets:string list -> ?on_event:(event -> unit) -> ?should_abort:(unit -> bool) -> registry -> string -> run_result

type exec_hook = {
  match_tag : string -> bool;
  on_success : state_dir:string -> shared_dir:string option -> trace:Trace.t -> exec_key:Digest.t -> stdout:string -> stderr:string -> unit;
  on_failure : state_dir:string -> cwd:string option -> since_time:float -> stdout:string -> stderr:string -> string list;
}

val register_exec_hook : exec_hook -> unit
val register_compiler_tool : string -> unit

