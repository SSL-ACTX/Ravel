open Effect.Deep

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

type traversal = {
  rules : string list;
  planned_execs : Effects.exec_spec list;
  files_read : string list;
  oracles : string list;
  edges : (string * string * bool) list;
  file_edges : (string * string) list;
}

let dedup_preserve xs =
  let seen = Hashtbl.create 32 in
  List.filter (fun x ->
    if Hashtbl.mem seen x then false
    else (Hashtbl.replace seen x (); true)
  ) xs

let traverse_dag reg root_key =
  let memo : (string, Artifact.t) Hashtbl.t = Hashtbl.create 64 in
  let oracle_cache : (string * Digest.t, string) Hashtbl.t = Hashtbl.create 32 in
  let rules = ref [] in
  let planned_execs = ref [] in
  let files_read = ref [] in
  let oracles = ref [] in
  let edges = ref [] in
  let file_edges = ref [] in

  let rec eval : 'r. string -> string list -> (unit -> 'r) -> 'r =
   fun (type r) current_rule stack (fn : unit -> r) ->
    match_with fn ()
      {
        retc = (fun x -> x);
        exnc = raise;
        effc =
          (fun (type a) (eff : a Effect.t) ->
            match eff with
            | Effects.Need req_key ->
              Some
                (fun (k : (a, r) continuation) ->
                  edges := (current_rule, req_key, false) :: !edges;
                  let art = resolve_key stack req_key in
                  continue k art)
            | Effects.Need_cutoff req_key ->
              Some
                (fun (k : (a, r) continuation) ->
                  edges := (current_rule, req_key, true) :: !edges;
                  let art = resolve_key stack req_key in
                  continue k art)
            | Effects.Read_file path ->
              Some
                (fun (k : (a, r) continuation) ->
                  files_read := path :: !files_read;
                  file_edges := (current_rule, path) :: !file_edges;
                  let content =
                    if Sys.file_exists path && not (Sys.is_directory path) then
                      In_channel.with_open_bin path In_channel.input_all
                    else ""
                  in
                  continue k content)
            | Effects.Oracle { id; input; persist = _; fn = ofn } ->
              Some
                (fun (k : (a, r) continuation) ->
                  oracles := id :: !oracles;
                  let key = (id, Digest.string input) in
                  let out =
                    match Hashtbl.find_opt oracle_cache key with
                    | Some v -> v
                    | None ->
                      let v = ofn () in
                      Hashtbl.replace oracle_cache key v;
                      v
                  in
                  continue k out)
            | Effects.Exec spec ->
              Some
                (fun (k : (a, r) continuation) ->
                  planned_execs := spec :: !planned_execs;
                  let arts =
                    List.map (fun p ->
                      {
                        Artifact.path = p;
                        kind = Artifact.File;
                        content_hash = Digest.string ("DRY:" ^ p);
                        cutoff_hash = None;
                      }
                    ) spec.outputs
                  in
                  continue k arts)
            | Effects.Par thunks ->
              Some
                (fun (k : (a, r) continuation) ->
                  let res = List.map (fun th -> eval current_rule stack th) thunks in
                  continue k res)
            | _ -> None);
      }

  and resolve_key stack key : Artifact.t =
    if List.mem key stack then
      raise (Sched.Cyclic_dependency (List.rev (key :: stack)));
    match Hashtbl.find_opt memo key with
    | Some art -> art
    | None ->
      rules := key :: !rules;
      let fn =
        match Sched.resolve_rule_opt reg key with
        | Some f -> f
        | None -> raise (Sched.Missing_rule key)
      in
      let art = eval key (key :: stack) fn in
      Hashtbl.replace memo key art;
      art
  in

  ignore (resolve_key [] root_key);
  {
    rules = List.rev !rules;
    planned_execs = List.rev !planned_execs;
    files_read = dedup_preserve (List.rev !files_read);
    oracles = dedup_preserve (List.rev !oracles);
    edges = dedup_preserve (List.rev !edges);
    file_edges = dedup_preserve (List.rev !file_edges);
  }

let dry_run reg root_key =
  (traverse_dag reg root_key).planned_execs

let audit reg root_key =
  let tr = traverse_dag reg root_key in
  let exec_inputs =
    List.concat_map (fun (s : Effects.exec_spec) ->
      List.map (fun (a : Artifact.t) -> a.path) s.inputs
    ) tr.planned_execs
  in
  let executables =
    List.map (fun (s : Effects.exec_spec) -> s.prog) tr.planned_execs
    |> dedup_preserve
  in
  let env_keys =
    List.concat_map (fun (s : Effects.exec_spec) -> List.map fst s.env) tr.planned_execs
    |> dedup_preserve
    |> List.sort String.compare
  in
  {
    rules = tr.rules;
    files_read = dedup_preserve (tr.files_read @ exec_inputs);
    executables;
    env_keys;
    oracles = tr.oracles;
  }

let dot reg root_key =
  let tr = traverse_dag reg root_key in
  let buf = Buffer.create 512 in
  let esc s =
    let b = Buffer.create (String.length s) in
    String.iter (function
      | '"' -> Buffer.add_string b "\\\""
      | '\\' -> Buffer.add_string b "\\\\"
      | c -> Buffer.add_char b c
    ) s;
    Buffer.contents b
  in
  Buffer.add_string buf "digraph ravel {\n  rankdir=LR;\n";
  List.iter (fun r ->
    Buffer.add_string buf (Printf.sprintf "  \"%s\" [shape=box];\n" (esc r))
  ) tr.rules;
  List.iter (fun f ->
    Buffer.add_string buf (Printf.sprintf "  \"file:%s\" [shape=ellipse, label=\"%s\"];\n" (esc f) (esc f))
  ) tr.files_read;
  List.iter (fun (src, dst, is_cutoff) ->
    let style = if is_cutoff then " [style=dashed, label=\"cutoff\"]" else "" in
    Buffer.add_string buf (Printf.sprintf "  \"%s\" -> \"%s\"%s;\n" (esc src) (esc dst) style)
  ) tr.edges;
  List.iter (fun (rule, file) ->
    Buffer.add_string buf (Printf.sprintf "  \"%s\" -> \"file:%s\" [style=dotted];\n" (esc rule) (esc file))
  ) tr.file_edges;
  Buffer.add_string buf "}\n";
  Buffer.contents buf

let explain_why ?(state_dir = ".ravel") reg root_key =
  let cas = Cas.create state_dir in
  let trace = Trace.load_readonly state_dir in
  let visited = Hashtbl.create 64 in
  let _ = reg in

  let rec check_key stack key =
    if List.mem key stack then
      [Printf.sprintf "%s: cyclic dependency" key]
    else
      match Hashtbl.find_opt visited key with
      | Some r -> r
      | None ->
        let reasons =
          if Trace.is_rule_stale trace key then
            [Printf.sprintf "%s: manifest/helper changed (stale rule epoch)" key]
          else
          match Trace.find_rule trace key with
          | None -> [Printf.sprintf "%s: no previous build record in trace" key]
          | Some r ->
            if not (Cas.has_artifact cas r.result) then
              [Printf.sprintf "%s: output missing from CAS (%s)" key r.result.path]
            else
              let rec walk_deps = function
                | [] -> []
                | dep :: rest ->
                  let d_reasons =
                    match dep with
                    | Trace.Obs_file_read { path; hash } ->
                      if not (Sys.file_exists path) || Sys.is_directory path then
                        [Printf.sprintf "%s: input file missing: %s" key path]
                      else if not (Digest.equal (Digest.file path) hash) then
                        [Printf.sprintf "%s: input file modified: %s" key path]
                      else []
                    | Trace.Obs_need { key = dep_k; hash } ->
                      let sub = check_key (key :: stack) dep_k in
                      if sub <> [] then
                        (Printf.sprintf "%s -> depends on %s" key dep_k) :: sub
                      else begin
                        match Trace.find_rule trace dep_k with
                        | Some dr when Digest.equal dr.result.content_hash hash -> []
                        | _ -> [Printf.sprintf "%s: dependency content hash changed: %s" key dep_k]
                      end
                    | Trace.Obs_need_cutoff { key = dep_k; hash } ->
                      let sub = check_key (key :: stack) dep_k in
                      if sub <> [] then
                        (Printf.sprintf "%s -> checks cutoff of %s" key dep_k) :: sub
                      else begin
                        match Trace.find_rule trace dep_k with
                        | Some dr when Digest.equal (Artifact.effective_hash dr.result) hash -> []
                        | _ -> [Printf.sprintf "%s: dependency cutoff hash changed: %s" key dep_k]
                      end
                    | Trace.Obs_oracle { id; input_hash; output_hash } ->
                      (match Trace.find_oracle trace id input_hash with
                      | Some o when Digest.equal o.output_hash output_hash -> []
                      | _ -> [Printf.sprintf "%s: oracle '%s' requires validation" key id])
                    | Trace.Obs_exec { exec_key; _ } ->
                      (match Trace.find_exec trace exec_key with
                      | Some ex when List.for_all (Cas.has_artifact cas) ex.outputs -> []
                      | _ -> [Printf.sprintf "%s: exec outputs missing from CAS" key])
                  in
                  if d_reasons <> [] then d_reasons else walk_deps rest
              in
              walk_deps r.deps
        in
        Hashtbl.replace visited key reasons;
        reasons
  in
  check_key [] root_key

let take n xs =
  let rec loop i acc = function
    | [] -> List.rev acc
    | _ when i <= 0 -> List.rev acc
    | x :: rest -> loop (i - 1) (x :: acc) rest
  in
  loop n [] xs

let stats ?(state_dir = ".ravel") ?(limit = 10) () =
  let cas = Cas.create state_dir in
  let trace = Trace.load_readonly state_dir in
  let rules = Trace.all_rules trace in
  let execs = Trace.all_execs trace in
  let sorted_rules =
    List.sort (fun (a : Trace.rule_record) (b : Trace.rule_record) ->
      compare b.duration_ms a.duration_ms
    ) rules
  in
  let sorted_execs =
    List.sort (fun (a : Trace.exec_record) (b : Trace.exec_record) ->
      compare b.duration_ms a.duration_ms
    ) execs
  in
  let live_blobs, live_bytes, dead_blobs, dead_bytes =
    let arts =
      List.map (fun (r : Trace.rule_record) -> r.result) rules
      @ List.concat_map (fun (e : Trace.exec_record) -> e.outputs) execs
    in
    let keep_hashes = Cas.all_referenced_hashes cas arts in
    Cas.gc cas ~keep_hashes ~prune:false
  in
  {
    rule_count = List.length rules;
    exec_count = List.length execs;
    top_rules = take limit sorted_rules;
    top_execs = take limit sorted_execs;
    cas_blobs = live_blobs + dead_blobs;
    cas_bytes = live_bytes + dead_bytes;
  }

let gc ?(state_dir = ".ravel") ?(prune = false) () =
  let cas = Cas.create state_dir in
  let trace = Trace.load_readonly state_dir in
  let rules = Trace.all_rules trace in
  let live_exec_keys =
    List.concat_map (fun (r : Trace.rule_record) ->
      List.filter_map (function
        | Trace.Obs_exec { exec_key; _ } -> Some exec_key
        | _ -> None
      ) r.deps
    ) rules
  in
  let live_execs =
    List.filter (fun (e : Trace.exec_record) ->
      List.exists (Digest.equal e.exec_key) live_exec_keys
    ) (Trace.all_execs trace)
  in
  let arts =
    List.map (fun (r : Trace.rule_record) -> r.result) rules
    @ List.concat_map (fun (e : Trace.exec_record) -> e.outputs) live_execs
  in
  let keep_hashes = Cas.all_referenced_hashes cas arts in
  let live_blobs, live_bytes, dead_blobs, dead_bytes = Cas.gc cas ~keep_hashes ~prune in
  if prune then begin
    let rw_trace = Trace.open_store state_dir in
    Trace.prune_unreferenced_execs rw_trace ~keep_exec_keys:live_exec_keys;
    Trace.close rw_trace
  end;
  { live_blobs; live_bytes; dead_blobs; dead_bytes; pruned = prune }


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

type trust_plugin = {
  tp_name : string;
  tp_is_proof_source : string -> bool;
  tp_scan_proof_file : string -> trust_finding list;
  tp_check_exec_flags : Effects.exec_spec -> trust_finding list;
  tp_deep_check : config:Sched.config -> Effects.exec_spec list -> trust_finding list * trust_finding list;
}

let trust_plugins : trust_plugin list ref = ref []
let register_trust_plugin p = trust_plugins := !trust_plugins @ [p]

let trust_allow_fns : (trust_finding -> string option) list ref = ref []
let register_trust_allow_fn fn = trust_allow_fns := !trust_allow_fns @ [fn]

let is_proof_source p =
  List.exists (fun (tp : trust_plugin) -> tp.tp_is_proof_source p) !trust_plugins

let is_tcb_source p =
  let is_code =
    List.exists (fun ext -> String.ends_with ~suffix:ext p)
      [".c"; ".h"; ".cc"; ".cpp"; ".hpp"; ".rs"; ".ml"; ".mli"; ".mly"; ".mll"; ".s"; ".S"; ".sh"]
  in
  is_code
  && not (String.starts_with ~prefix:"dist/" p)
  && not (String.starts_with ~prefix:".cache/" p)
  && not (String.ends_with ~suffix:".toml" p)
  && not (String.starts_with ~prefix:"/" p)

let trust ?(deep = false) ?(config = Sched.default_config ()) reg root_key =
  let tr = traverse_dag reg root_key in
  let exec_inputs =
    List.concat_map (fun (s : Effects.exec_spec) ->
      List.map (fun (a : Artifact.t) -> a.path) s.inputs
    ) tr.planned_execs
  in
  let all_files = dedup_preserve (tr.files_read @ exec_inputs) in
  let verified_files = List.filter is_proof_source all_files in
  let tcb_sources = List.filter is_tcb_source all_files in
  let executables =
    List.map (fun (s : Effects.exec_spec) -> s.prog) tr.planned_execs
    |> dedup_preserve
  in
  let raw_flags =
    List.concat_map (fun (tp : trust_plugin) ->
      List.concat_map tp.tp_check_exec_flags tr.planned_execs
    ) !trust_plugins
  in
  let raw_proofs =
    List.concat_map (fun (tp : trust_plugin) ->
      List.concat_map tp.tp_scan_proof_file verified_files
    ) !trust_plugins
  in
  let deep_assumes, erasure_warnings =
    if not deep then ([], [])
    else
      List.fold_left (fun (acc_p, acc_e) (tp : trust_plugin) ->
        let p, e = tp.tp_deep_check ~config tr.planned_execs in
        (acc_p @ p, acc_e @ e)
      ) ([], []) !trust_plugins
  in
  let allows = Sched.trust_allowlist reg in
  let match_allow (f : trust_finding) =
    match
      List.find_opt (fun (a : Sched.trust_allow_rule) ->
        (f.file = a.allow_file || String.ends_with ~suffix:("/" ^ a.allow_file) f.file || String.ends_with ~suffix:a.allow_file f.file)
        && (match a.allow_kind with None -> true | Some k -> k = f.kind)
        && (match a.allow_line with None -> true | Some l -> l = f.line)
      ) allows
    with
    | Some a -> Some a.reason
    | None -> List.find_map (fun fn -> fn f) !trust_allow_fns
  in
  let partition_holes xs =
    let unapp = ref [] in
    let app = ref [] in
    List.iter (fun f ->
      match match_allow f with
      | Some reason -> app := { finding = f; reason } :: !app
      | None -> unapp := f :: !unapp
    ) xs;
    (List.rev !unapp, List.rev !app)
  in
  let flag_holes, app_flags = partition_holes raw_flags in
  let proof_holes, app_proofs = partition_holes (raw_proofs @ deep_assumes) in
  {
    verified_files;
    tcb_sources;
    executables;
    oracles = tr.oracles;
    flag_holes;
    proof_holes;
    approved_holes = app_flags @ app_proofs;
    erasure_warnings;
    deep_checked = deep;
  }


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

let rule_self_ms (r : Trace.rule_record) =
  let exec_sum =
    List.fold_left (fun acc -> function
      | Trace.Obs_exec { duration_ms; _ } -> acc + duration_ms
      | _ -> acc
    ) 0 r.deps
  in
  if exec_sum > 0 then exec_sum
  else
    let has_child_rules =
      List.exists (function
        | Trace.Obs_need _ | Trace.Obs_need_cutoff _ -> true
        | _ -> false
      ) r.deps
    in
    if has_child_rules then 0 else r.duration_ms

let rule_child_keys (r : Trace.rule_record) =
  List.filter_map (function
    | Trace.Obs_need { key; _ } | Trace.Obs_need_cutoff { key; _ } -> Some key
    | _ -> None
  ) r.deps

let perf ?(state_dir = ".ravel") ?(threshold_pct = 20.0) target =
  let trace = Trace.load_readonly state_dir in
  let memo_cp : (string, int * crit_step list) Hashtbl.t = Hashtbl.create 64 in
  let visited = Hashtbl.create 64 in
  let total_work_ms = ref 0 in
  let reachable_rules = ref [] in

  let rec cp stack key =
    if List.mem key stack then (0, [])
    else
      match Hashtbl.find_opt memo_cp key with
      | Some res -> res
      | None ->
        let res =
          match Trace.find_rule trace key with
          | None -> (0, [])
          | Some r ->
            let self_ms = rule_self_ms r in
            if not (Hashtbl.mem visited key) then begin
              Hashtbl.replace visited key ();
              total_work_ms := !total_work_ms + self_ms;
              reachable_rules := r :: !reachable_rules
            end;
            let best_child_ms, best_child_path =
              List.fold_left (fun (bm, bp) ck ->
                let cm, cp_list = cp (key :: stack) ck in
                if cm > bm then (cm, cp_list) else (bm, bp)
              ) (0, []) (rule_child_keys r)
            in
            let cum_ms = self_ms + best_child_ms in
            let step = { rule_key = key; self_ms; cum_ms; peak_rss_kb = r.peak_rss_kb } in
            let path = if self_ms > 0 then best_child_path @ [step] else best_child_path in
            (cum_ms, path)
        in
        Hashtbl.replace memo_cp key res;
        res
  in
  let critical_ms, critical_path = cp [] target in

  let has_baseline, regressions, improvements =
    match Trace.load_baseline state_dir with
    | None -> (false, [], [])
    | Some base ->
      let regs = ref [] in
      let imps = ref [] in
      List.iter (fun (r : Trace.rule_record) ->
        match Trace.find_rule base r.rule_key with
        | None -> ()
        | Some old_r ->
          let new_ms = rule_self_ms r in
          let old_ms = rule_self_ms old_r in
          let delta_ms = new_ms - old_ms in
          if old_ms >= 50 && abs delta_ms >= 100 then begin
            let pct = (float_of_int delta_ms /. float_of_int old_ms) *. 100.0 in
            let entry = {
              diff_key = r.rule_key;
              old_ms; new_ms;
              old_rss_kb = old_r.peak_rss_kb;
              new_rss_kb = r.peak_rss_kb;
              pct_ms = pct;
            } in
            if pct >= threshold_pct then regs := entry :: !regs
            else if pct <= -.threshold_pct then imps := entry :: !imps
          end
      ) !reachable_rules;
      let regs_sorted = List.sort (fun a b -> compare b.pct_ms a.pct_ms) !regs in
      let imps_sorted = List.sort (fun a b -> compare a.pct_ms b.pct_ms) !imps in
      (true, regs_sorted, imps_sorted)
  in
  {
    target;
    critical_ms;
    total_work_ms = !total_work_ms;
    critical_path;
    has_baseline;
    regressions;
    improvements;
  }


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

let rec rm_rf_dir path =
  if Sys.file_exists path then begin
    let st = Unix.lstat path in
    match st.Unix.st_kind with
    | Unix.S_DIR ->
      Array.iter (fun name -> rm_rf_dir (Filename.concat path name)) (Sys.readdir path);
      (try Unix.rmdir path with Unix.Unix_error _ -> ())
    | _ ->
      (try Unix.unlink path with Unix.Unix_error _ -> ())
  end

let collect_trace_artifacts trace root_key =
  let seen = Hashtbl.create 64 in
  let items = ref [] in
  let rec walk stack key =
    if List.mem key stack || Hashtbl.mem seen key then ()
    else begin
      Hashtbl.replace seen key ();
      match Trace.find_rule trace key with
      | None -> ()
      | Some r ->
        List.iter (function
          | Trace.Obs_need { key = ck; _ }
          | Trace.Obs_need_cutoff { key = ck; _ } -> walk (key :: stack) ck
          | _ -> ()
        ) r.deps;
        if r.result.kind <> Artifact.Virtual then
          items := (key, r.result.path, r.result.content_hash) :: !items
    end
  in
  walk [] root_key;
  List.rev !items

let replay ?(state_dir = ".ravel") ?on_event reg target =
  let cfg1 = Sched.default_config ~state_dir () in
  ignore (Sched.run ~config:cfg1 ?on_event reg target);
  let trace1 = Trace.load_readonly state_dir in
  let items1 = collect_trace_artifacts trace1 target in

  let tmp_dir = Filename.temp_dir "ravel_replay_" "" in
  let tmp_state = Filename.concat tmp_dir ".ravel" in
  let cfg2 = Sched.default_config ~state_dir:tmp_state () in
  let items2_tbl = Hashtbl.create 64 in
  Fun.protect
    ~finally:(fun () -> rm_rf_dir tmp_dir)
    (fun () ->
      ignore (Sched.run ~config:cfg2 ~shared_dir:None ?on_event reg target);
      let trace2 = Trace.load_readonly tmp_state in
      List.iter (fun (k, p, h) -> Hashtbl.replace items2_tbl (k, p) h)
        (collect_trace_artifacts trace2 target));

  let checked =
    List.map (fun (k, path, hash_a) ->
      let hash_b =
        match Hashtbl.find_opt items2_tbl (k, path) with
        | Some h -> h
        | None -> Digest.string ("MISSING:" ^ path)
      in
      {
        replay_key = k;
        path;
        hash_a;
        hash_b;
        deterministic = Digest.equal hash_a hash_b;
      }
    ) items1
  in
  let all_deterministic = List.for_all (fun it -> it.deterministic) checked in
  { target; items = checked; all_deterministic }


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

let verify_integrity ?(state_dir = ".ravel") ?(check_cas_hashes = true) () =
  let cas = Cas.create state_dir in
  let trace = Trace.load_readonly state_dir in
  let rules = Trace.all_rules trace in
  let execs = Trace.all_execs trace in
  let issues = ref [] in
  let ws_match = ref 0 in
  let ws_drift = ref 0 in
  let ws_miss = ref 0 in
  let short8 d = String.sub (Digest.to_hex d) 0 8 in

  List.iter (fun (e : Trace.exec_record) ->
    List.iter (fun (a : Artifact.t) ->
      if not (Cas.has_artifact cas a) then
        issues := {
          int_scope = "cas";
          int_target = a.path;
          int_detail = Printf.sprintf "exec %s (%s) references missing CAS blob %s" e.tag (short8 e.exec_key) (short8 a.content_hash);
        } :: !issues
    ) e.outputs
  ) execs;

  List.iter (fun (r : Trace.rule_record) ->
    if not (Cas.has_artifact cas r.result) then
      issues := {
        int_scope = "trace";
        int_target = r.rule_key;
        int_detail = Printf.sprintf "rule result %s (%s) missing from CAS" r.result.path (short8 r.result.content_hash);
      } :: !issues
    else if r.result.kind <> Artifact.Virtual then begin
      let exists =
        match r.result.kind with
        | Artifact.File -> Sys.file_exists r.result.path && not (Sys.is_directory r.result.path)
        | Artifact.Dir_tree -> Sys.file_exists r.result.path && Sys.is_directory r.result.path
        | Artifact.Virtual -> true
      in
      if not exists then incr ws_miss
      else begin
        let actual = Artifact.of_path r.result.path in
        if Digest.equal actual.content_hash r.result.content_hash then incr ws_match
        else begin
          incr ws_drift;
          issues := {
            int_scope = "workspace";
            int_target = r.result.path;
            int_detail = Printf.sprintf "workspace differs from trace for %s (trace=%s, disk=%s)"
              r.rule_key (short8 r.result.content_hash) (short8 actual.content_hash);
          } :: !issues
        end
      end
    end
  ) rules;

  let checked_blobs =
    if not check_cas_hashes then 0
    else
      let n, bad = Cas.verify_blobs cas in
      List.iter (fun (expected, actual) ->
        issues := {
          int_scope = "cas";
          int_target = expected;
          int_detail = Printf.sprintf "CAS blob corrupt (filename=%s, actual=%s)" expected actual;
        } :: !issues
      ) bad;
      n
  in
  {
    checked_rules = List.length rules;
    checked_execs = List.length execs;
    checked_blobs;
    workspace_matches = !ws_match;
    workspace_drifted = !ws_drift;
    workspace_missing = !ws_miss;
    issues = List.rev !issues;
  }

let read_flight_log ?(state_dir = ".ravel") () =
  let p = Filename.concat state_dir "flight.log" in
  if not (Sys.file_exists p) then []
  else
    In_channel.with_open_bin p In_channel.input_all
    |> String.split_on_char '\n'
    |> List.filter (fun l -> String.trim l <> "")
