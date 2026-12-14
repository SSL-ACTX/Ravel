open Ravel_kernel

let tmp_dir () =
  let p = Filename.temp_dir "ravel_test_" "" in
  p

let test_parallel_fanout () =
  let dir = tmp_dir () in
  let reg = Sched.create_registry () in
  Sched.add_rule reg "root" (fun () ->
    let t0 = Unix.gettimeofday () in
    let outs =
      Effects.par_map (fun i ->
        let out = Filename.concat dir (Printf.sprintf "p%d.txt" i) in
        let arts = Effects.exec ~outputs:[out] "sh"
          ["-c"; Printf.sprintf "sleep 0.15 && echo %d > %s" i out]
        in
        List.hd arts
      ) [1; 2; 3; 4]
    in
    let dt = Unix.gettimeofday () -. t0 in
    assert (List.length outs = 4);
    assert (dt < 0.40); (* 4 x 0.15s in parallel must be < 0.40s *)
    List.hd outs
  );
  let mem : Mem.config = { max_cpus = 4; reserve_kb = 64_000; default_mem_kb = 32_000; avail_kb_fn = (fun () -> 4_000_000) } in
  let config : Sched.config = { state_dir = Filename.concat dir ".ravel"; mem } in
  ignore (Sched.run ~config reg "root");
  Printf.printf "[PASS] test_parallel_fanout\n%!"

let test_diamond_single_flight () =
  let dir = tmp_dir () in
  let reg = Sched.create_registry () in
  let d_runs = ref 0 in
  let touch name text =
    let p = Filename.concat dir name in
    Out_channel.with_open_bin p (fun oc -> output_string oc text);
    Artifact.of_file p
  in
  Sched.add_rule reg "D" (fun () ->
    incr d_runs;
    (* Force an async yield so B and C both hit D while D is Running *)
    let p = Filename.concat dir "d.txt" in
    List.hd (Effects.exec ~outputs:[p] "sh" ["-c"; "sleep 0.05 && echo d > " ^ p])
  );
  Sched.add_rule reg "B" (fun () ->
    let d = Effects.need "D" in
    touch "b.txt" ("b+" ^ Digest.to_hex d.content_hash)
  );
  Sched.add_rule reg "C" (fun () ->
    let d = Effects.need "D" in
    touch "c.txt" ("c+" ^ Digest.to_hex d.content_hash)
  );
  Sched.add_rule reg "A" (fun () ->
    let bc = Effects.par [
      (fun () -> Effects.need "B");
      (fun () -> Effects.need "C");
    ] in
    assert (List.length bc = 2);
    touch "a.txt" "a"
  );
  let config = Sched.default_config ~state_dir:(Filename.concat dir ".ravel") () in
  let res = Sched.run ~config reg "A" in
  assert (!d_runs = 1);
  assert (List.length (Hashtbl.find res.deps_by_rule "B") = 1);
  assert (List.length (Hashtbl.find res.deps_by_rule "C") = 1);
  Printf.printf "[PASS] test_diamond_single_flight\n%!"

let test_cycle_detection () =
  let reg = Sched.create_registry () in
  Sched.add_rule reg "A" (fun () -> Effects.need "B");
  Sched.add_rule reg "B" (fun () -> Effects.need "C");
  Sched.add_rule reg "C" (fun () -> Effects.need "A");
  let raised =
    try
      let config = Sched.default_config ~state_dir:(Filename.concat (tmp_dir ()) ".ravel") () in
      ignore (Sched.run ~config reg "A");
      false
    with Sched.Cyclic_dependency path ->
      assert (path = ["A"; "B"; "C"; "A"]);
      true
  in
  assert raised;
  Printf.printf "[PASS] test_cycle_detection\n%!"

let test_pgid_sigkill_tree () =
  let dir = tmp_dir () in
  let pid_file = Filename.concat dir "grandchild.pid" in
  let path_env =
    match Sys.getenv_opt "PATH" with
    | Some p -> [ ("PATH", p) ]
    | None -> []
  in
  let h =
    Proc.spawn
      ~prog:"sh"
      ~args:["-c"; Printf.sprintf "sleep 30 & echo $! > %s; wait" pid_file]
      ~env:path_env
      ()
  in
  let rec wait_pid_file tries =
    if Sys.file_exists pid_file then
      let s = String.trim (In_channel.with_open_bin pid_file In_channel.input_all) in
      if s <> "" then int_of_string s
      else if tries > 0 then (Unix.sleepf 0.01; wait_pid_file (tries - 1))
      else failwith "empty pid file"
    else if tries > 0 then (Unix.sleepf 0.01; wait_pid_file (tries - 1))
    else failwith "pid file never created"
  in
  let grandchild_pid = wait_pid_file 100 in
  assert (Proc.pid_alive grandchild_pid);
  Proc.kill_pgid h;
  let rec wait_dead pid tries =
    if not (Proc.pid_alive pid) then ()
    else if tries > 0 then (Unix.sleepf 0.01; wait_dead pid (tries - 1))
    else assert (not (Proc.pid_alive pid))
  in
  wait_dead grandchild_pid 50;
  Printf.printf "[PASS] test_pgid_sigkill_tree\n%!"

let test_should_abort_kills_pgid () =
  let dir = tmp_dir () in
  let pid_file = Filename.concat dir "bg.pid" in
  let out = Filename.concat dir "done.txt" in
  let reg = Sched.create_registry () in
  Sched.add_rule reg "slow" (fun () ->
    List.hd (Effects.exec ~outputs:[out] "sh"
      ["-c"; Printf.sprintf "sleep 20 & echo $! > %s; wait; echo ok > %s" pid_file out]));
  let config = Sched.default_config ~state_dir:(Filename.concat dir ".ravel") () in
  let should_abort () = Sys.file_exists pid_file in
  let aborted =
    try
      ignore (Sched.run ~config ~should_abort reg "slow");
      false
    with Sched.Build_aborted -> true
  in
  assert aborted;
  let gpid = int_of_string (String.trim (In_channel.with_open_bin pid_file In_channel.input_all)) in
  let rec wait_dead pid tries =
    if not (Proc.pid_alive pid) then ()
    else if tries > 0 then (Unix.sleepf 0.01; wait_dead pid (tries - 1))
    else assert (not (Proc.pid_alive pid))
  in
  wait_dead gpid 50;
  Printf.printf "[PASS] test_should_abort_kills_pgid\n%!"

let () =
  test_parallel_fanout ();
  test_diamond_single_flight ();
  test_cycle_detection ();
  test_pgid_sigkill_tree ();
  test_should_abort_kills_pgid ()
