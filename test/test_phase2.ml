open Ravel_kernel

let write_file path s =
  Out_channel.with_open_bin path (fun oc -> output_string oc s)

let read_file path =
  In_channel.with_open_bin path In_channel.input_all

let test_incremental_and_cas_restore () =
  let dir = Filename.temp_dir "ravel_p2_inc_" "" in
  let state_dir = Filename.concat dir ".ravel" in
  let config = Sched.default_config ~state_dir () in
  let src = Filename.concat dir "in.txt" in
  let mid = Filename.concat dir "mid.txt" in
  let dst = Filename.concat dir "out.txt" in
  write_file src "hello";

  let mk_reg () =
    let reg = Sched.create_registry () in
    Sched.add_rule reg "mid" (fun () ->
      let txt = Effects.read_file src in
      let inp = Artifact.of_file src in
      List.hd (Effects.exec ~inputs:[inp] ~outputs:[mid] "sh"
        ["-c"; Printf.sprintf "printf '%%s!' '%s' > %s" txt mid]))
    ;
    Sched.add_rule reg "out" (fun () ->
      let m = Effects.need "mid" in
      let txt = read_file m.path in
      List.hd (Effects.exec ~inputs:[m] ~outputs:[dst] "sh"
        ["-c"; Printf.sprintf "printf '%%s?' '%s' > %s" txt dst]))
    ;
    reg
  in

  (* 1. Cold build: executes both steps *)
  let r1 = Sched.run ~config (mk_reg ()) "out" in
  assert (r1.execs_run = 2);
  assert (read_file dst = "hello!?");

  (* 2. Warm rebuild with no edits: 0 executions *)
  let r2 = Sched.run ~config (mk_reg ()) "out" in
  assert (r2.execs_run = 0);
  assert (r2.cache_hits >= 1);

  (* 3. Delete workspace output, verify CAS restores it with 0 executions *)
  Unix.unlink dst;
  assert (not (Sys.file_exists dst));
  let r3 = Sched.run ~config (mk_reg ()) "out" in
  assert (r3.execs_run = 0);
  assert (read_file dst = "hello!?");

  (* 4. Mutate source: rebuilds both *)
  write_file src "world";
  let r4 = Sched.run ~config (mk_reg ()) "out" in
  assert (r4.execs_run = 2);
  assert (read_file dst = "world!?");
  Printf.printf "[PASS] test_incremental_and_cas_restore\n%!"

let test_early_cutoff () =
  let dir = Filename.temp_dir "ravel_p2_cut_" "" in
  let state_dir = Filename.concat dir ".ravel" in
  let config = Sched.default_config ~state_dir () in
  let src_impl = Filename.concat dir "foo.impl" in
  let src_iface = Filename.concat dir "foo.iface" in
  let out_up = Filename.concat dir "foo.checked" in
  let out_down = Filename.concat dir "bar.checked" in
  write_file src_impl "proof_v1";
  write_file src_iface "sig_v1";

  let mk_reg () =
    let reg = Sched.create_registry () in
    Sched.add_rule reg "upstream" (fun () ->
      let impl = Effects.read_file src_impl in
      let iface = Effects.read_file src_iface in
      let cutoff_fn _ = Some (Digest.file src_iface) in
      List.hd (Effects.exec
        ~inputs:[Artifact.of_file src_impl; Artifact.of_file src_iface]
        ~cutoff_fn
        ~outputs:[out_up]
        "sh" ["-c"; Printf.sprintf "printf '%%s:%%s' '%s' '%s' > %s" iface impl out_up]))
    ;
    Sched.add_rule reg "downstream" (fun () ->
      let up = Effects.need_cutoff "upstream" in
      List.hd (Effects.exec
        ~inputs:[up]
        ~outputs:[out_down]
        "sh" ["-c"; Printf.sprintf "echo done > %s" out_down]))
    ;
    reg
  in

  let r1 = Sched.run ~config (mk_reg ()) "downstream" in
  assert (r1.execs_run = 2);

  (* Change impl ONLY; iface unchanged -> upstream rebuilds, downstream skips via cutoff! *)
  write_file src_impl "proof_v2";
  let r2 = Sched.run ~config (mk_reg ()) "downstream" in
  assert (r2.execs_run = 1);

  (* Change iface -> both rebuild *)
  write_file src_iface "sig_v2";
  let r3 = Sched.run ~config (mk_reg ()) "downstream" in
  assert (r3.execs_run = 2);
  Printf.printf "[PASS] test_early_cutoff\n%!"

let test_trace_crash_recovery () =
  let dir = Filename.temp_dir "ravel_p2_wal_" "" in
  let state_dir = Filename.concat dir ".ravel" in
  let tr = Trace.open_store state_dir in
  let f = Filename.concat dir "a.txt" in
  write_file f "abc";
  let art = Artifact.of_file f in
  Trace.record_rule tr {
    rule_key = "k1";
    deps = [];
    result = art;
    peak_rss_kb = 12345;
    duration_ms = 42;
  };
  (* Append corrupt partial tail bytes directly to trace.log without closing *)
  let log_path = Filename.concat state_dir "trace.log" in
  let oc = open_out_gen [Open_wronly; Open_append; Open_binary] 0o644 log_path in
  output_string oc "\x99\x00\x00\x00CORRUPT_TAIL";
  close_out oc;

  (* Reopen without calling compact/close first -> must recover k1 and truncate garbage *)
  let tr2 = Trace.open_store state_dir in
  (match Trace.find_rule tr2 "k1" with
  | Some r -> assert (r.peak_rss_kb = 12345 && Digest.equal r.result.content_hash art.content_hash)
  | None -> failwith "lost k1 across simulated crash");
  Trace.close tr2;
  Printf.printf "[PASS] test_trace_crash_recovery\n%!"

let test_memory_thermostat () =
  let dir = Filename.temp_dir "ravel_p2_mem_" "" in
  let state_dir = Filename.concat dir ".ravel" in
  (* 200 MB avail, 50 MB reserve => 150 MB usable budget, max_cpus = 4 *)
  let mem : Mem.config = {
    max_cpus = 4;
    reserve_kb = 50_000;
    default_mem_kb = 65_536;
    avail_kb_fn = (fun () -> 200_000);
  } in
  let config : Sched.config = { state_dir; mem } in
  let reg = Sched.create_registry () in

  (* 4 jobs x 100 MB = serialized by thermostat (1 at a time => >= 0.44s) *)
  Sched.add_rule reg "heavy" (fun () ->
    let outs = Effects.par_map (fun i ->
      let p = Filename.concat dir (Printf.sprintf "h%d.txt" i) in
      List.hd (Effects.exec ~mem_hint_kb:100_000 ~outputs:[p] "sh"
        ["-c"; Printf.sprintf "sleep 0.12 && echo %d > %s" i p])
    ) [1; 2; 3; 4] in
    List.hd outs
  );

  (* 4 jobs x 30 MB = 120 MB <= 150 MB => all 4 concurrent (< 0.30s) *)
  Sched.add_rule reg "light" (fun () ->
    let outs = Effects.par_map (fun i ->
      let p = Filename.concat dir (Printf.sprintf "l%d.txt" i) in
      List.hd (Effects.exec ~mem_hint_kb:30_000 ~outputs:[p] "sh"
        ["-c"; Printf.sprintf "sleep 0.12 && echo %d > %s" i p])
    ) [1; 2; 3; 4] in
    List.hd outs
  );

  let t0 = Unix.gettimeofday () in
  ignore (Sched.run ~config reg "heavy");
  let dt_heavy = Unix.gettimeofday () -. t0 in
  assert (dt_heavy >= 0.42);

  let t1 = Unix.gettimeofday () in
  ignore (Sched.run ~config reg "light");
  let dt_light = Unix.gettimeofday () -. t1 in
  assert (dt_light < 0.32);
  Printf.printf "[PASS] test_memory_thermostat (heavy=%.2fs, light=%.2fs)\n%!" dt_heavy dt_light

let test_persistent_oracle () =
  let dir = Filename.temp_dir "ravel_p2_oracle_" "" in
  let state_dir = Filename.concat dir ".ravel" in
  let config = Sched.default_config ~state_dir () in
  let out = Filename.concat dir "out.txt" in
  let calls = ref 0 in
  let mk_reg ~rule_key ~id persist =
    let reg = Sched.create_registry () in
    Sched.add_rule reg rule_key (fun () ->
      let v = Effects.oracle ~persist ~id ~input:"same-key" (fun () ->
        incr calls;
        "probe-val")
      in
      let f = Filename.concat dir (rule_key ^ ".in.txt") in
      let o = Filename.concat dir (rule_key ^ ".out.txt") in
      write_file f v;
      List.hd (Effects.exec ~inputs:[Artifact.of_file f] ~outputs:[o] "sh"
        ["-c"; Printf.sprintf "cp %s %s" f o]));
    reg
  in
  let _ = out in
  ignore (Sched.run ~config (mk_reg ~rule_key:"r_p" ~id:"test.probe.persist" true) "r_p");
  assert (!calls = 1);
  ignore (Sched.run ~config (mk_reg ~rule_key:"r_p" ~id:"test.probe.persist" true) "r_p");
  assert (!calls = 1);
  ignore (Sched.run ~config (mk_reg ~rule_key:"r_v" ~id:"test.probe.volatile" false) "r_v");
  assert (!calls = 2);
  ignore (Sched.run ~config (mk_reg ~rule_key:"r_v" ~id:"test.probe.volatile" false) "r_v");
  assert (!calls = 3);
  Printf.printf "[PASS] test_persistent_oracle\n%!"

let test_virtual_and_phony () =
  let dir = Filename.temp_dir "ravel_p2_phony_" "" in
  let state_dir = Filename.concat dir ".ravel" in
  let config = Sched.default_config ~state_dir () in
  let src_a = Filename.concat dir "a.in" in
  let out_a = Filename.concat dir "a.out" in
  let out_b = Filename.concat dir "b.out" in
  write_file src_a "v1";

  let reg = Sched.create_registry () in
  Sched.add_rule reg "t_a" (fun () ->
    let _ = Effects.read_file src_a in
    List.hd (Effects.exec ~inputs:[Artifact.of_file src_a] ~outputs:[out_a] "sh"
      ["-c"; Printf.sprintf "cp %s %s" src_a out_a]));
  Sched.add_rule reg "t_b" (fun () ->
    List.hd (Effects.exec ~outputs:[out_b] "sh"
      ["-c"; Printf.sprintf "echo b > %s" out_b]));
  Sched.add_phony reg "all" ["t_a"; "t_b"];

  let r1 = Sched.run ~config reg "all" in
  assert (r1.artifact.kind = Artifact.Virtual);
  assert (r1.execs_run = 2);

  let r2 = Sched.run ~config reg "all" in
  assert (r2.execs_run = 0);

  write_file src_a "v2";
  let r3 = Sched.run ~config reg "all" in
  assert (r3.execs_run = 1);
  assert (not (Digest.equal r1.artifact.content_hash r3.artifact.content_hash));
  Printf.printf "[PASS] test_virtual_and_phony\n%!"

let test_stat_cache_racy_and_hit () =
  let dir = Filename.temp_dir "ravel_p2_stat_" "" in
  let state_dir = Filename.concat dir ".ravel" in
  let f = Filename.concat dir "data.txt" in
  write_file f "aaaa";
  let t_old = Unix.gettimeofday () -. 10.0 in
  Unix.utimes f t_old t_old;

  let h1 = Digest.with_stat_cache ~state_dir (fun () -> Digest.file f) in
  assert (Sys.file_exists (Filename.concat state_dir "stat.cache"));
  let h2 = Digest.with_stat_cache ~state_dir (fun () -> Digest.file f) in
  assert (Digest.equal h1 h2);

  (* Same size, different content + new mtime -> must detect change *)
  write_file f "bbbb";
  Unix.utimes f (t_old +. 1.0) (t_old +. 1.0);
  let h3 = Digest.with_stat_cache ~state_dir (fun () -> Digest.file f) in
  assert (not (Digest.equal h1 h3));
  Printf.printf "[PASS] test_stat_cache_racy_and_hit\n%!"

let test_shared_cas_cross_project () =
  let root = Filename.temp_dir "ravel_p2_shared_" "" in
  let shared = Filename.concat root "shared_cas" in
  let proj_a = Filename.concat root "proj_a" in
  let proj_b = Filename.concat root "proj_b" in
  Unix.mkdir proj_a 0o755;
  Unix.mkdir proj_b 0o755;

  let run_in_proj dir =
    let prev = Sys.getcwd () in
    Sys.chdir dir;
    Fun.protect ~finally:(fun () -> Sys.chdir prev) (fun () ->
      write_file "src.txt" "shared-payload";
      let config = Sched.default_config ~state_dir:".ravel" () in
      let reg = Sched.create_registry () in
      Sched.add_rule reg "all" (fun () ->
        let _ = Effects.read_file "src.txt" in
        List.hd (Effects.exec
          ~env:[]
          ~inputs:[Artifact.of_file "src.txt"]
          ~outputs:["dist/out.txt"]
          "/bin/sh" ["-c"; "cp src.txt dist/out.txt"]));
      Sched.run ~config ~shared_dir:(Some shared) reg "all")
  in

  (* Wait: on Termux /bin/sh might not exist; resolve sh dynamically *)
  let sh_bin =
    let ic = Unix.open_process_in "command -v sh" in
    let p = String.trim (input_line ic) in
    ignore (Unix.close_process_in ic);
    p
  in
  let run_proj dir =
    let prev = Sys.getcwd () in
    Sys.chdir dir;
    Fun.protect ~finally:(fun () -> Sys.chdir prev) (fun () ->
      write_file "src.txt" "shared-payload";
      let config = Sched.default_config ~state_dir:".ravel" () in
      let reg = Sched.create_registry () in
      Sched.add_rule reg "all" (fun () ->
        let _ = Effects.read_file "src.txt" in
        List.hd (Effects.exec
          ~env:[]
          ~inputs:[Artifact.of_file "src.txt"]
          ~outputs:["dist/out.txt"]
          sh_bin ["-c"; "cp src.txt dist/out.txt"]));
      Sched.run ~config ~shared_dir:(Some shared) reg "all")
  in
  let _ = run_in_proj in

  let ra = run_proj proj_a in
  assert (ra.execs_run = 1);
  assert (read_file (Filename.concat proj_a "dist/out.txt") = "shared-payload");

  (* Completely separate project B with empty .ravel/ must hit Shared CAS with 0 execs! *)
  let rb = run_proj proj_b in
  assert (rb.execs_run = 0);
  assert (rb.cache_hits >= 1);
  assert (read_file (Filename.concat proj_b "dist/out.txt") = "shared-payload");

  let execs, blobs, _ = Trace.shared_stats shared in
  assert (execs = 1 && blobs >= 1);
  Printf.printf "[PASS] test_shared_cas_cross_project\n%!"

let test_per_slot_rss_and_critical_dispatch () =
  let dir = Filename.temp_dir "ravel_p2_heft_" "" in
  let state_dir = Filename.concat dir ".ravel" in
  let log_file = Filename.concat dir "order.log" in
  let out_leaf = Filename.concat dir "leaf.out" in
  let out_crit = Filename.concat dir "crit.out" in
  let out_top = Filename.concat dir "top.out" in

  (* 1. Verify per-slot RSS doesn't get polluted by a heavy outlier on the same tag *)
  let tr = Trace.open_store state_dir in
  let heavy_art = Artifact.virtual_ "heavy.out" [] in
  Trace.record_exec tr {
    exec_key = Digest.string "heavy-k";
    tag = "fstar";
    outputs = [heavy_art];
    peak_rss_kb = 900_000;
    duration_ms = 500;
  };
  let light_art = Artifact.virtual_ "light.out" [] in
  Trace.record_exec tr {
    exec_key = Digest.string "light-k";
    tag = "fstar";
    outputs = [light_art];
    peak_rss_kb = 80_000;
    duration_ms = 100;
  };
  Trace.close tr;

  let tr2 = Trace.load_readonly state_dir in
  assert (Trace.find_slot_rss tr2 ~tag:"fstar" ~outputs:["light.out"] = Some 80_000);
  assert (Trace.find_slot_rss tr2 ~tag:"fstar" ~outputs:["heavy.out"] = Some 900_000);

  (* 2. With max_cpus=1, critical-path node (blocked downstream chain) dispatches BEFORE independent leaf *)
  let mem_cfg = { (Mem.default_config ()) with max_cpus = 1 } in
  let config : Sched.config = { state_dir = Filename.concat dir ".ravel_heft"; mem = mem_cfg } in
  let reg = Sched.create_registry () in
  Sched.add_rule reg "leaf_fast" (fun () ->
    List.hd (Effects.exec ~tag:"leaf" ~outputs:[out_leaf] "sh"
      ["-c"; Printf.sprintf "echo leaf >> %s; echo ok > %s" log_file out_leaf]));
  Sched.add_rule reg "crit_root" (fun () ->
    List.hd (Effects.exec ~tag:"crit" ~outputs:[out_crit] "sh"
      ["-c"; Printf.sprintf "echo crit >> %s; echo ok > %s" log_file out_crit]));
  Sched.add_rule reg "mid_a" (fun () -> Effects.need "crit_root");
  Sched.add_rule reg "mid_b" (fun () -> Effects.need "mid_a");
  Sched.add_rule reg "top" (fun () ->
    let _ = Effects.par [
      (fun () -> Effects.need "leaf_fast");
      (fun () -> Effects.need "mid_b");
    ] in
    List.hd (Effects.exec ~tag:"top" ~outputs:[out_top] "sh" ["-c"; "echo ok > " ^ out_top]));

  ignore (Sched.run ~config ~shared_dir:None reg "top");
  let lines = String.split_on_char '\n' (String.trim (In_channel.with_open_bin log_file In_channel.input_all)) in
  assert (List.hd lines = "crit");
  Printf.printf "[PASS] test_per_slot_rss_and_critical_dispatch\n%!"

let test_dir_tree_exec_cache_and_need () =
  let dir = Filename.temp_dir "ravel_p2_dirtree_" "" in
  let state_dir = Filename.concat dir ".ravel" in
  let config = Sched.default_config ~state_dir () in
  let src = Filename.concat dir "in.txt" in
  let out_dir = Filename.concat dir "emit_dir" in
  let final_out = Filename.concat dir "final.txt" in
  let tag_file = Filename.concat dir "mode.txt" in
  write_file src "hello";
  write_file tag_file "v1";

  let mk_reg () =
    let reg = Sched.create_registry () in
    Sched.add_rule reg "emit_dir" (fun () ->
      let _ = Effects.read_file tag_file in
      let s = Effects.read_file src in
      let inp = Artifact.of_file src in
      List.hd (Effects.exec ~tag:"krml" ~inputs:[inp] ~outputs:[out_dir] "sh"
        ["-c"; Printf.sprintf "mkdir -p %s && printf '%%s' '%s' > %s/a.c" out_dir s out_dir]));
    Sched.add_rule reg "consume" (fun () ->
      let d = Effects.need "emit_dir" in
      assert (d.kind = Artifact.Dir_tree);
      let c_file = Filename.concat d.path "a.c" in
      List.hd (Effects.exec ~tag:"cc" ~inputs:[d] ~outputs:[final_out] "sh"
        ["-c"; Printf.sprintf "cp %s %s" c_file final_out]));
    reg
  in

  (* 1. Cold build *)
  let r1 = Sched.run ~config ~shared_dir:None (mk_reg ()) "consume" in
  assert (r1.execs_run = 2);
  assert (read_file final_out = "hello");

  (* 2. Warm rebuild (exercises Obs_need on Dir_tree) *)
  let r2 = Sched.run ~config ~shared_dir:None (mk_reg ()) "consume" in
  assert (r2.execs_run = 0);

  (* 3. Re-run emit_dir rule body with same exec_key (exercises local_hit on Dir_tree) *)
  write_file tag_file "v2";
  let r3 = Sched.run ~config ~shared_dir:None (mk_reg ()) "consume" in
  assert (r3.execs_run = 0);

  (* 4. Delete out_dir/a.c + out_dir, verify local CAS restores Dir_tree with 0 execs *)
  Unix.unlink (Filename.concat out_dir "a.c");
  Unix.rmdir out_dir;
  let r4 = Sched.run ~config ~shared_dir:None (mk_reg ()) "consume" in
  assert (r4.execs_run = 0);
  assert (read_file (Filename.concat out_dir "a.c") = "hello");

  (* 5. Mutate input after CAS restore -> re-exec must succeed even if a.c was 0o444 hardlink *)
  write_file src "world";
  let r5 = Sched.run ~config ~shared_dir:None (mk_reg ()) "consume" in
  assert (r5.execs_run = 2);
  assert (read_file final_out = "world");
  Printf.printf "[PASS] test_dir_tree_exec_cache_and_need\n%!"

let test_cas_materialize_updates_mtime () =
  let dir = Filename.temp_dir "ravel_p2_mtime_" "" in
  let state_dir = Filename.concat dir ".ravel" in
  let cas = Cas.create state_dir in
  let src = Filename.concat dir "src.checked" in
  write_file src "checked-data";
  let art = Artifact.of_file src in
  Cas.store_artifact cas art;
  (* Backdate the CAS blob (and unlink workspace file) *)
  let hex = Digest.to_hex art.content_hash in
  let blob = Filename.concat (Filename.concat (Cas.root cas) (String.sub hex 0 2)) (String.sub hex 2 (String.length hex - 2)) in
  let old_t = Unix.gettimeofday () -. 3600.0 in
  (try Unix.utimes blob old_t old_t with Unix.Unix_error _ -> ());
  Unix.unlink src;
  Cas.materialize_artifact cas art;
  let st = Unix.stat src in
  assert (st.Unix.st_mtime > old_t +. 1800.0);
  Printf.printf "[PASS] test_cas_materialize_updates_mtime\n%!"

let test_cutoff_alias_does_not_clobber () =
  let dir = Filename.temp_dir "ravel_p2_alias_" "" in
  let state_dir = Filename.concat dir ".ravel" in
  let config = Sched.default_config ~state_dir () in
  let impl = Filename.concat dir "mod.fst" in
  let iface = Filename.concat dir "mod.fsti" in
  let chk = Filename.concat dir "mod.checked" in
  write_file impl "v1";
  write_file iface "sig";
  let mk_reg () =
    let reg = Sched.create_registry () in
    Sched.add_rule reg "inner" (fun () ->
      let s = Effects.read_file impl in
      let cutoff_fn _ = Some (Digest.file iface) in
      List.hd (Effects.exec ~inputs:[Artifact.of_file impl] ~cutoff_fn ~outputs:[chk] "sh"
        ["-c"; Printf.sprintf "printf '%%s' '%s' > %s" s chk]));
    Sched.add_rule reg "alias" (fun () -> Effects.need_cutoff "inner");
    reg
  in
  let r1 = Sched.run ~config ~shared_dir:None (mk_reg ()) "alias" in
  assert (r1.execs_run = 1);
  assert (read_file chk = "v1");
  write_file impl "v2";
  let r2 = Sched.run ~config ~shared_dir:None (mk_reg ()) "alias" in
  assert (r2.execs_run = 1);
  assert (read_file chk = "v2");
  assert (Digest.equal r2.artifact.content_hash (Digest.string "v2"));
  Printf.printf "[PASS] test_cutoff_alias_does_not_clobber\n%!"

let test_write_conflict_and_flight_recorder () =
  let dir = Filename.temp_dir "ravel_p2_conflict_" "" in
  let state_dir = Filename.concat dir ".ravel" in
  let config = Sched.default_config ~state_dir () in
  let shared_out = Filename.concat dir "shared.txt" in
  let reg = Sched.create_registry () in
  Sched.add_rule reg "a" (fun () ->
    List.hd (Effects.exec ~tag:"w1" ~outputs:[shared_out] "sh" ["-c"; "echo one > " ^ shared_out]));
  Sched.add_rule reg "b" (fun () ->
    List.hd (Effects.exec ~tag:"w2" ~outputs:[shared_out] "sh" ["-c"; "echo two > " ^ shared_out]));
  Sched.add_phony reg "both" ["a"; "b"];
  let caught =
    try ignore (Sched.run ~config ~shared_dir:None reg "both"); false
    with Sched.Write_conflict { path; _ } ->
      assert (path = shared_out);
      true
  in
  assert caught;
  let log = Handlers.read_flight_log ~state_dir () in
  assert (List.exists (fun l -> Driver.contains_sub l "CONFLICT") log);
  Printf.printf "[PASS] test_write_conflict_and_flight_recorder\n%!"

let test_exec_miss_diff_and_integrity () =
  let dir = Filename.temp_dir "ravel_p2_trace_" "" in
  let state_dir = Filename.concat dir ".ravel" in
  let config = Sched.default_config ~state_dir () in
  let src = Filename.concat dir "in.txt" in
  let out = Filename.concat dir "out.txt" in
  write_file src "v1";
  let mk_reg () =
    let reg = Sched.create_registry () in
    Sched.add_rule reg "all" (fun () ->
      let _ = Effects.read_file src in
      List.hd (Effects.exec ~tag:"cp" ~inputs:[Artifact.of_file src] ~outputs:[out] "sh"
        ["-c"; Printf.sprintf "cp %s %s" src out]));
    reg
  in
  let events = ref [] in
  ignore (Sched.run ~config ~shared_dir:None ~on_event:(fun ev -> events := ev :: !events) (mk_reg ()) "all");
  write_file src "v2";
  events := [];
  ignore (Sched.run ~config ~shared_dir:None ~on_event:(fun ev -> events := ev :: !events) (mk_reg ()) "all");
  let has_input_diff =
    List.exists (function
      | Sched.Trace_event { kind = "EXEC-MISS"; detail; _ } ->
        Driver.contains_sub detail "inputs:" && Driver.contains_sub detail "in.txt"
      | _ -> false
    ) !events
  in
  assert has_input_diff;
  let ir = Handlers.verify_integrity ~state_dir ~check_cas_hashes:true () in
  assert (ir.issues = []);
  assert (ir.checked_blobs >= 1);
  assert (ir.workspace_matches = 1);
  (* Simulate workspace drift and verify self-audit catches it *)
  write_file out "tampered";
  let ir2 = Handlers.verify_integrity ~state_dir ~check_cas_hashes:true () in
  assert (ir2.workspace_drifted = 1);
  assert (List.exists (fun (i : Handlers.integrity_issue) -> i.int_scope = "workspace") ir2.issues);
  Printf.printf "[PASS] test_exec_miss_diff_and_integrity\n%!"

let test_effects_ergonomics () =
  let dir = Filename.temp_dir "ravel_p2_erg_" "" in
  let state_dir = Filename.concat dir ".ravel" in
  let config = Sched.default_config ~state_dir () in
  let src = Filename.concat dir "src.txt" in
  let out = Filename.concat dir "out.txt" in
  write_file src "v1";
  let mk_reg () =
    let reg = Sched.create_registry () in
    Sched.add_rule reg "build" (fun () ->
      let inps = Effects.input_files [src] in
      Effects.exec1 ~tag:"build1" ~inputs:inps ~out "sh"
        ["-c"; Printf.sprintf "printf '%%s!' \"$(cat %s)\" > %s" (Filename.quote src) (Filename.quote out)]);
    Sched.add_rule reg "check" (fun () ->
      let b = Effects.need "build" in
      Effects.exec_unit ~tag:"check-u" ~inputs:[b] "sh"
        ["-c"; Printf.sprintf "test -s %s" (Filename.quote b.path)]);
    reg
  in
  let r1 = Sched.run ~config ~shared_dir:None (mk_reg ()) "check" in
  assert (r1.execs_run = 2);
  assert (r1.artifact.kind = Artifact.Virtual);
  assert (read_file out = "v1!");
  let r2 = Sched.run ~config ~shared_dir:None (mk_reg ()) "check" in
  assert (r2.execs_run = 0);
  write_file src "v2";
  let r3 = Sched.run ~config ~shared_dir:None (mk_reg ()) "check" in
  assert (r3.execs_run = 2);
  assert (read_file out = "v2!");
  Printf.printf "[PASS] test_effects_ergonomics\n%!"

let test_exec_check () =
  let dir = Filename.temp_dir "ravel_p2_check_" "" in
  let state_dir = Filename.concat dir ".ravel" in
  let config = Sched.default_config ~state_dir () in
  let src = Filename.concat dir "neg.in" in
  write_file src "bad_v1";

  let mk_reg () =
    let reg = Sched.create_registry () in
    Sched.add_rule reg "neg_ok" (fun () ->
      let inp = Effects.input_file src in
      Effects.exec_unit ~tag:"expect-fail" ~inputs:[inp]
        ~check:(fun ~code ~stdout:_ ~stderr ->
          if code <> 0 && Driver.contains_sub stderr "Syntax error" then Ok ()
          else Error "missing expected Syntax error")
        "sh" ["-c"; "echo 'Syntax error' >&2; exit 1"]);
    Sched.add_rule reg "neg_unexpected_pass" (fun () ->
      Effects.exec_unit ~tag:"expect-fail"
        ~check:(fun ~code ~stdout:_ ~stderr:_ ->
          if code <> 0 then Ok ()
          else Error "expected non-zero exit, got 0")
        "sh" ["-c"; "echo fine; exit 0"]);
    Sched.add_rule reg "neg_wrong_err" (fun () ->
      Effects.exec_unit ~tag:"expect-fail"
        ~check:(fun ~code:_ ~stdout:_ ~stderr ->
          if Driver.contains_sub stderr "Syntax error" then Ok ()
          else Error "expected Syntax error")
        "sh" ["-c"; "echo unrelated crash >&2; exit 2"]);
    reg
  in

  let r1 = Sched.run ~config ~shared_dir:None (mk_reg ()) "neg_ok" in
  assert (r1.execs_run = 1);
  assert (r1.artifact.kind = Artifact.Virtual);

  let r2 = Sched.run ~config ~shared_dir:None (mk_reg ()) "neg_ok" in
  assert (r2.execs_run = 0);

  let err_pass =
    try ignore (Sched.run ~config ~shared_dir:None (mk_reg ()) "neg_unexpected_pass"); ""
    with Sched.Exec_failed { code = 0; stderr; _ } -> stderr
  in
  assert (Driver.contains_sub err_pass "expected non-zero exit, got 0");

  let err_wrong =
    try ignore (Sched.run ~config ~shared_dir:None (mk_reg ()) "neg_wrong_err"); ""
    with Sched.Exec_failed { code = 2; stderr; _ } -> stderr
  in
  assert (Driver.contains_sub err_wrong "expected Syntax error");
  assert (Driver.contains_sub err_wrong "unrelated crash");
  Printf.printf "[PASS] test_exec_check\n%!"

let test_expect_fail () =
  let dir = Filename.temp_dir "ravel_p2_efail_" "" in
  let state_dir = Filename.concat dir ".ravel" in
  let config = Sched.default_config ~state_dir () in
  let src = Filename.concat dir "in.csm" in
  write_file src "bad_v1";

  let mk_reg () =
    let reg = Sched.create_registry () in
    Sched.add_rule reg "ok_any" (fun () ->
      Effects.expect_fail
        ~inputs:[Effects.input_file src]
        ~expect_any:["Error 19"; "Syntax error"]
        "sh" ["-c"; "echo 'Syntax error' >&2; exit 1"]);
    Sched.add_rule reg "ok_code" (fun () ->
      Effects.expect_fail
        ~codes:[2]
        ~expect_any:["bad"]
        "sh" ["-c"; "echo bad; exit 2"]);
    Sched.add_rule reg "bad_zero" (fun () ->
      Effects.expect_fail "sh" ["-c"; "exit 0"]);
    Sched.add_rule reg "bad_code" (fun () ->
      Effects.expect_fail ~codes:[2] "sh" ["-c"; "exit 1"]);
    Sched.add_rule reg "bad_msg" (fun () ->
      Effects.expect_fail ~expect_any:["Syntax error"] "sh" ["-c"; "echo other >&2; exit 1"]);
    reg
  in

  let r1 = Sched.run ~config ~shared_dir:None (mk_reg ()) "ok_any" in
  assert (r1.execs_run = 1);
  assert (r1.artifact.kind = Artifact.Virtual);

  let r2 = Sched.run ~config ~shared_dir:None (mk_reg ()) "ok_any" in
  assert (r2.execs_run = 0);

  let rc = Sched.run ~config ~shared_dir:None (mk_reg ()) "ok_code" in
  assert (rc.execs_run = 1);

  let err_zero =
    try ignore (Sched.run ~config ~shared_dir:None (mk_reg ()) "bad_zero"); ""
    with Sched.Exec_failed { code = 0; stderr; _ } -> stderr
  in
  assert (Driver.contains_sub err_zero "expected failure exit code, got 0");

  let err_code =
    try ignore (Sched.run ~config ~shared_dir:None (mk_reg ()) "bad_code"); ""
    with Sched.Exec_failed { code = 1; stderr; _ } -> stderr
  in
  assert (Driver.contains_sub err_code "expected failure exit code, got 1");

  let err_msg =
    try ignore (Sched.run ~config ~shared_dir:None (mk_reg ()) "bad_msg"); ""
    with Sched.Exec_failed { code = 1; stderr; _ } -> stderr
  in
  assert (Driver.contains_sub err_msg "failure output did not contain any of");
  assert (Driver.contains_sub err_msg "other");
  Printf.printf "[PASS] test_expect_fail\n%!"

let test_stdout_to_capture () =
  let dir = Filename.temp_dir "ravel_p2_stdout_" "" in
  let state_dir = Filename.concat dir ".ravel" in
  let config = Sched.default_config ~state_dir () in
  let src = Filename.concat dir "in.txt" in
  let out = Filename.concat dir "captured.txt" in
  let fail_out = Filename.concat dir "should_not_exist.txt" in
  write_file src "payload_v1";

  let mk_reg () =
    let reg = Sched.create_registry () in
    Sched.add_rule reg "cap" (fun () ->
      let inp = Effects.input_file src in
      Effects.exec1 ~tag:"cat-cap" ~inputs:[inp] ~stdout_to:out ~out "cat" [src]);
    Sched.add_rule reg "cap_fail" (fun () ->
      Effects.exec1 ~tag:"cat-fail" ~stdout_to:fail_out ~out:fail_out "sh"
        ["-c"; "echo partial; exit 1"]);
    reg
  in

  let r1 = Sched.run ~config ~shared_dir:None (mk_reg ()) "cap" in
  assert (r1.execs_run = 1);
  assert (read_file out = "payload_v1");

  let r2 = Sched.run ~config ~shared_dir:None (mk_reg ()) "cap" in
  assert (r2.execs_run = 0);

  Unix.unlink out;
  let r3 = Sched.run ~config ~shared_dir:None (mk_reg ()) "cap" in
  assert (r3.execs_run = 0);
  assert (read_file out = "payload_v1");

  write_file src "payload_v2";
  let r4 = Sched.run ~config ~shared_dir:None (mk_reg ()) "cap" in
  assert (r4.execs_run = 1);
  assert (read_file out = "payload_v2");

  let failed =
    try ignore (Sched.run ~config ~shared_dir:None (mk_reg ()) "cap_fail"); false
    with Sched.Exec_failed { code = 1; _ } -> true
  in
  assert failed;
  assert (not (Sys.file_exists fail_out));
  Printf.printf "[PASS] test_stdout_to_capture\n%!"

let () =
  test_effects_ergonomics ();
  test_write_conflict_and_flight_recorder ();
  test_exec_miss_diff_and_integrity ();
  test_cutoff_alias_does_not_clobber ();
  test_cas_materialize_updates_mtime ();
  test_dir_tree_exec_cache_and_need ();
  test_incremental_and_cas_restore ();
  test_early_cutoff ();
  test_trace_crash_recovery ();
  test_memory_thermostat ();
  test_persistent_oracle ();
  test_virtual_and_phony ();
  test_stat_cache_racy_and_hit ();
  test_shared_cas_cross_project ();
  test_per_slot_rss_and_critical_dispatch ();
  test_exec_check ();
  test_expect_fail ();
  test_stdout_to_capture ()
