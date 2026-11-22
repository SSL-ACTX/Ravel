type audit_report = {
  rules : string list;
  files_read : string list;
  executables : string list;
  env_keys : string list;
  oracles : string list;
}

type stats_report = {
  rule_count : int;
  exec_count : int;
  top_rules : Trace.rule_record list;
  top_execs : Trace.exec_record list;
  cas_blobs : int;
  cas_bytes : int;
}

type gc_report = {
  live_blobs : int;
  live_bytes : int;
  dead_blobs : int;
  dead_bytes : int;
  pruned : bool;
}

val dry_run : Sched.registry -> string -> Effects.exec_spec list
val explain_why : ?state_dir:string -> Sched.registry -> string -> string list
val audit : Sched.registry -> string -> audit_report
val dot : Sched.registry -> string -> string
val stats : ?state_dir:string -> ?limit:int -> unit -> stats_report
val gc : ?state_dir:string -> ?prune:bool -> unit -> gc_report

type trust_finding = {
  file : string;
  line : int;
  kind : string;
  snippet : string;
}

type approved_finding = {
  finding : trust_finding;
  reason : string;
}

type trust_report = {
  verified_files : string list;
  tcb_sources : string list;
  executables : string list;
  oracles : string list;
  flag_holes : trust_finding list;
  proof_holes : trust_finding list;
  approved_holes : approved_finding list;
  erasure_warnings : trust_finding list;
  deep_checked : bool;
}

val trust : ?deep:bool -> ?config:Sched.config -> Sched.registry -> string -> trust_report

type trust_plugin = {
  tp_name : string;
  tp_is_proof_source : string -> bool;
  tp_scan_proof_file : string -> trust_finding list;
  tp_check_exec_flags : Effects.exec_spec -> trust_finding list;
  tp_deep_check : config:Sched.config -> Effects.exec_spec list -> trust_finding list * trust_finding list;
}

val register_trust_plugin : trust_plugin -> unit
val register_trust_allow_fn : (trust_finding -> string option) -> unit


type crit_step = {
  rule_key : string;
  self_ms : int;
  cum_ms : int;
  peak_rss_kb : int;
}

type diff_entry = {
  diff_key : string;
  old_ms : int;
  new_ms : int;
  old_rss_kb : int;
  new_rss_kb : int;
  pct_ms : float;
}

type perf_report = {
  target : string;
  critical_ms : int;
  total_work_ms : int;
  critical_path : crit_step list;
  has_baseline : bool;
  regressions : diff_entry list;
  improvements : diff_entry list;
}

val perf : ?state_dir:string -> ?threshold_pct:float -> string -> perf_report

type replay_item = {
  replay_key : string;
  path : string;
  hash_a : Digest.t;
  hash_b : Digest.t;
  deterministic : bool;
}

type replay_report = {
  target : string;
  items : replay_item list;
  all_deterministic : bool;
}

val replay : ?state_dir:string -> ?on_event:(Sched.event -> unit) -> Sched.registry -> string -> replay_report

type integrity_issue = {
  int_scope : string;
  int_target : string;
  int_detail : string;
}

type integrity_report = {
  checked_rules : int;
  checked_execs : int;
  checked_blobs : int;
  workspace_matches : int;
  workspace_drifted : int;
  workspace_missing : int;
  issues : integrity_issue list;
}

val verify_integrity : ?state_dir:string -> ?check_cas_hashes:bool -> unit -> integrity_report
val read_flight_log : ?state_dir:string -> unit -> string list
