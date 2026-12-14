(* lib/kernel/trace.mli *)
type dep_obs =
  | Obs_file_read of { path : string; hash : Digest.t }
  | Obs_need of { key : string; hash : Digest.t }
  | Obs_need_cutoff of { key : string; hash : Digest.t }
  | Obs_oracle of { id : string; input_hash : Digest.t; output_hash : Digest.t }
  | Obs_exec of { exec_key : Digest.t; peak_rss_kb : int; duration_ms : int }

type rule_record = {
  rule_key : string;
  deps : dep_obs list;
  result : Artifact.t;
  peak_rss_kb : int;
  duration_ms : int;
}

type exec_record = {
  exec_key : Digest.t;
  tag : string;
  outputs : Artifact.t list;
  peak_rss_kb : int;
  duration_ms : int;
}

type oracle_record = {
  id : string;
  input_hash : Digest.t;
  output : string;
  output_hash : Digest.t;
}

type query_stat = {
  q_name : string;
  q_index : int;
  q_status : string;
  q_ms : int;
  q_fuel : int;
  q_ifuel : int;
  q_rlimit : int;
  q_used_hints : bool;
  q_used_rlimit_milli : int;
}

type exec_queries = {
  eq_exec_key : Digest.t;
  eq_queries : query_stat list;
}

type t

val open_store : string -> t
val find_rule : t -> string -> rule_record option
val find_exec : t -> Digest.t -> exec_record option
val find_oracle : t -> string -> Digest.t -> oracle_record option
val find_queries : t -> Digest.t -> query_stat list
val peak_rss_for_tag : t -> string -> int
val median_rss_for_tag : t -> string -> int
val find_slot_rss : t -> tag:string -> outputs:string list -> int option
val find_slot_ms : t -> tag:string -> outputs:string list -> int
val compute_blevels : t -> (string, int) Hashtbl.t
val peak_rss_for_exec : t -> tag:string -> outputs:string list -> int option
val duration_for_exec : t -> tag:string -> outputs:string list -> int option
val peak_rss_for_rule : t -> string -> int
val record_rule : t -> rule_record -> unit
val record_exec : t -> exec_record -> unit
val record_oracle : t -> oracle_record -> unit
val record_queries : t -> Digest.t -> query_stat list -> unit
val sync_rules_epoch : t -> string -> unit
val is_rule_stale : t -> string -> bool
val compact : t -> unit
val load_readonly : string -> t
val load_baseline : string -> t option
val save_baseline : string -> int * int
val all_rules : t -> rule_record list
val all_execs : t -> exec_record list
val prune_unreferenced_execs : t -> keep_exec_keys:Digest.t list -> unit
val close : t -> unit

val shared_dir : unit -> string option
val shared_find_exec : string -> Cas.t -> Digest.t -> exec_record option
val shared_store_exec : string -> local_cas:Cas.t -> exec_record -> unit
val shared_find_queries : string -> Digest.t -> query_stat list
val shared_store_queries : string -> Digest.t -> query_stat list -> unit
val shared_stats : string -> int * int * int
val shared_clean : string -> int * int
