open Ravel_kernel

let write_file path s =
  Out_channel.with_open_bin path (fun oc -> output_string oc s)

let setup_synthetic_dag dir =
  let in_c = Filename.concat dir "c.in" in
  let out_c = Filename.concat dir "c.out" in
  let out_b = Filename.concat dir "b.out" in
  let out_a = Filename.concat dir "a.out" in
  write_file in_c "v1";

  let reg = Sched.create_registry () in
  Sched.add_rule reg "C" (fun () ->
    let s = Effects.read_file in_c in
    List.hd (Effects.exec ~tag:"gen_c" ~inputs:[Artifact.of_file in_c] ~outputs:[out_c] "sh"
      ["-c"; Printf.sprintf "printf '%s' > %s" s out_c])
  );
  Sched.add_rule reg "B" (fun () ->
    let c = Effects.need_cutoff "C" in
    List.hd (Effects.exec ~tag:"gen_b" ~inputs:[c] ~outputs:[out_b] "sh"
      ["-c"; Printf.sprintf "cp %s %s" c.path out_b])
  );
  Sched.add_rule reg "A" (fun () ->
    let b = Effects.need "B" in
    List.hd (Effects.exec ~tag:"link_a" ~inputs:[b] ~outputs:[out_a] "sh"
      ["-c"; Printf.sprintf "cp %s %s" b.path out_a])
  );
  (reg, in_c, out_a)

let test_dry_run_and_audit_and_dot () =
  let dir = Filename.temp_dir "ravel_p3_diag_" "" in
  let reg, _, out_a = setup_synthetic_dag dir in

  (* dry-run must plan 3 execs without creating out_a *)
  let planned = Handlers.dry_run reg "A" in
  assert (List.length planned = 3);
  assert (not (Sys.file_exists out_a));

  (* audit must capture rules, sh executable, and input file *)
  let rep = Handlers.audit reg "A" in
  assert (rep.rules = ["A"; "B"; "C"]);
  assert (List.mem "sh" rep.executables);
  assert (List.exists (fun p -> Filename.basename p = "c.in") rep.files_read);

  (* dot output must contain graph structure and cutoff edge *)
  let dot = Handlers.dot reg "A" in
  assert (String.starts_with ~prefix:"digraph ravel" dot);
  assert (List.exists (fun line -> String.contains line '-') (String.split_on_char '\n' dot));
  Printf.printf "[PASS] test_dry_run_and_audit_and_dot\n%!"

let test_why_stats_and_gc () =
  let dir = Filename.temp_dir "ravel_p3_why_" "" in
  let state_dir = Filename.concat dir ".ravel" in
  let config = Sched.default_config ~state_dir () in
  let reg, in_c, _ = setup_synthetic_dag dir in

  (* Before first build *)
  let w0 = Handlers.explain_why ~state_dir reg "A" in
  assert (w0 = ["A: no previous build record in trace"]);

  (* First build *)
  ignore (Sched.run ~config reg "A");
  assert (Handlers.explain_why ~state_dir reg "A" = []);

  (* Modify c.in -> explain_why must trace A -> B -> C -> c.in *)
  write_file in_c "v2";
  let w1 = Handlers.explain_why ~state_dir reg "A" in
  assert (List.length w1 = 3);
  assert (List.exists (fun s -> String.ends_with ~suffix:"c.in" s) w1);

  (* Rebuild v2 -> old v1 CAS blobs become dead *)
  ignore (Sched.run ~config reg "A");
  let st = Handlers.stats ~state_dir () in
  assert (st.rule_count = 3);
  assert (st.exec_count >= 3);

  let g_dry = Handlers.gc ~state_dir ~prune:false () in
  assert (g_dry.dead_blobs >= 1);
  let g_pruned = Handlers.gc ~state_dir ~prune:true () in
  assert (g_pruned.pruned);
  let g_after = Handlers.gc ~state_dir ~prune:false () in
  assert (g_after.dead_blobs = 0);
  Printf.printf "[PASS] test_why_stats_and_gc\n%!"

let test_trust_plugin_hook () =
  let dir = Filename.temp_dir "ravel_p3_trust_" "" in
  let hole_src = Filename.concat dir "Hole.ml" in
  write_file hole_src "let bad () = Obj.magic ()\n";
  Handlers.register_trust_plugin {
    tp_name = "mock-plug";
    tp_is_proof_source = (fun p -> Filename.basename p = "Hole.ml");
    tp_scan_proof_file = (fun p ->
      if Filename.basename p = "Hole.ml" then
        [{ Handlers.file = p; line = 1; kind = "magic"; snippet = "Obj.magic ()" }]
      else []);
    tp_check_exec_flags = (fun s ->
      if List.mem "--unsafe" s.args then
        [{ Handlers.file = s.prog; line = 0; kind = "unsafe-flag"; snippet = "--unsafe" }]
      else []);
    tp_deep_check = (fun ~config:_ _ -> ([], []));
  };
  let reg = Sched.create_registry () in
  Sched.add_rule reg "t" (fun () ->
    let _ = Effects.read_file hole_src in
    List.hd (Effects.exec ~outputs:[Filename.concat dir "t.out"] "sh" ["--unsafe"; "-c"; "echo ok"]));
  let rep = Handlers.trust reg "t" in
  assert (List.length rep.proof_holes = 1);
  assert (List.length rep.flag_holes = 1);
  Sched.allow_trust reg ~reason:"Approved mock" hole_src;
  let rep2 = Handlers.trust reg "t" in
  assert (rep2.proof_holes = []);
  assert (List.length rep2.approved_holes = 1);
  Printf.printf "[PASS] test_trust_plugin_hook\n%!"

let test_perf_critical_path_and_baseline () =
  let dir = Filename.temp_dir "ravel_p3_perf_" "" in
  let state_dir = Filename.concat dir ".ravel" in
  let config = Sched.default_config ~state_dir () in
  let out_fast = Filename.concat dir "fast.out" in
  let out_slow = Filename.concat dir "slow.out" in
  let out_top = Filename.concat dir "top.out" in
  let reg = Sched.create_registry () in
  let cfg_file = Filename.concat dir "sleep.cfg" in
  write_file cfg_file "0.22";

  Sched.add_rule reg "fast_leaf" (fun () ->
    List.hd (Effects.exec ~tag:"fast" ~outputs:[out_fast] "sh" ["-c"; "sleep 0.03 && echo f > " ^ out_fast]));
  Sched.add_rule reg "slow_leaf" (fun () ->
    let dur = String.trim (Effects.read_file cfg_file) in
    List.hd (Effects.exec ~tag:"slow" ~inputs:[Artifact.of_file cfg_file] ~outputs:[out_slow] "sh"
      ["-c"; Printf.sprintf "sleep %s && echo s > %s" dur out_slow]));
  Sched.add_rule reg "top" (fun () ->
    let f = Effects.need "fast_leaf" in
    let sl = Effects.need "slow_leaf" in
    List.hd (Effects.exec ~tag:"top" ~inputs:[f; sl] ~outputs:[out_top] "sh" ["-c"; "echo t > " ^ out_top]));

  ignore (Sched.run ~config ~shared_dir:None reg "top");
  let rep1 = Handlers.perf ~state_dir "top" in
  assert (rep1.critical_ms >= 200);
  assert (List.exists (fun (st : Handlers.crit_step) -> st.rule_key = "slow_leaf") rep1.critical_path);
  assert (not (List.exists (fun (st : Handlers.crit_step) -> st.rule_key = "fast_leaf") rep1.critical_path));
  assert (not rep1.has_baseline);

  ignore (Trace.save_baseline state_dir);
  (* Simulate a proof slowdown on slow_leaf *)
  write_file cfg_file "0.45";
  ignore (Sched.run ~config ~shared_dir:None reg "top");
  let rep2 = Handlers.perf ~state_dir "top" in
  assert rep2.has_baseline;
  assert (List.exists (fun (d : Handlers.diff_entry) -> d.diff_key = "slow_leaf" && d.pct_ms >= 20.0) rep2.regressions);
  Printf.printf "[PASS] test_perf_critical_path_and_baseline\n%!"

let test_replay_determinism () =
  let dir = Filename.temp_dir "ravel_p3_replay_" "" in
  let state_dir = Filename.concat dir ".ravel" in
  let det_out = Filename.concat dir "det.txt" in
  let nondet_out = Filename.concat dir "nondet.txt" in
  let counter = ref 0 in
  let reg = Sched.create_registry () in

  Sched.add_rule reg "det" (fun () ->
    List.hd (Effects.exec ~tag:"det" ~outputs:[det_out] "sh" ["-c"; "echo fixed > " ^ det_out]));

  Sched.add_rule reg "nondet" (fun () ->
    incr counter;
    List.hd (Effects.exec ~tag:"nondet" ~outputs:[nondet_out] "sh"
      ["-c"; Printf.sprintf "echo run_%d > %s" !counter nondet_out]));

  let rep_ok = Handlers.replay ~state_dir reg "det" in
  assert rep_ok.all_deterministic;
  assert (List.length rep_ok.items = 1);

  let rep_bad = Handlers.replay ~state_dir reg "nondet" in
  assert (not rep_bad.all_deterministic);
  assert (List.exists (fun (it : Handlers.replay_item) -> not it.deterministic && it.path = nondet_out) rep_bad.items);
  Printf.printf "[PASS] test_replay_determinism\n%!"

let test_kernel_extension_hooks () =
  let dir = Filename.temp_dir "ravel_p3_hooks_" "" in
  let state_dir = Filename.concat dir ".ravel" in
  let config = Sched.default_config ~state_dir () in
  let out = Filename.concat dir "hook.out" in
  let seen_ok = ref false in
  let seen_fail = ref false in
  Sched.register_compiler_tool "custom_cc";
  Sched.register_exec_hook {
    match_tag = (fun t -> t = "hook_tag");
    on_success = (fun ~state_dir:_ ~shared_dir:_ ~trace:_ ~exec_key:_ ~stdout ~stderr:_ ->
      if Driver.contains_sub stdout "HOOK_OK" then seen_ok := true);
    on_failure = (fun ~state_dir:_ ~cwd:_ ~since_time:_ ~stdout:_ ~stderr:_ ->
      seen_fail := true;
      ["HOOK_NOTE:captured"]);
  };
  let reg = Sched.create_registry () in
  Sched.add_rule reg "ok" (fun () ->
    List.hd (Effects.exec ~tag:"hook_tag" ~outputs:[out] "sh" ["-c"; "echo HOOK_OK; echo ok > " ^ out]));
  Sched.add_rule reg "bad" (fun () ->
    List.hd (Effects.exec ~tag:"hook_tag" ~outputs:[out ^ ".bad"] "sh" ["-c"; "exit 1"]));
  ignore (Sched.run ~config ~shared_dir:None reg "ok");
  assert !seen_ok;
  let err =
    try ignore (Sched.run ~config ~shared_dir:None reg "bad"); ""
    with Sched.Exec_failed { stderr; _ } -> stderr
  in
  assert !seen_fail;
  assert (Driver.contains_sub err "HOOK_NOTE:captured");
  Printf.printf "[PASS] test_kernel_extension_hooks\n%!"

let () =
  test_dry_run_and_audit_and_dot ();
  test_why_stats_and_gc ();
  test_trust_plugin_hook ();
  test_perf_critical_path_and_baseline ();
  test_replay_determinism ();
  test_kernel_extension_hooks ()
