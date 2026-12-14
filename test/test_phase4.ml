open Ravel_kernel
open Ravel_std

let write_file path s =
  Out_channel.with_open_bin path (fun oc -> output_string oc s)

let read_file path =
  In_channel.with_open_bin path In_channel.input_all

let test_dep_parsers () =
  let fstar_sample =
    "dist/Foo.fst.checked: \\\n  src/Foo.fst \\\n  dist/Bar.fsti.checked \\\n  /opt/fstar/Prims.fst\n\n" ^
    "dist/Foo.ml: dist/Foo.fst.checked\n"
  in
  let parsed = Fstar.parse_dep_full fstar_sample in
  assert (List.assoc "dist/Foo.fst.checked" parsed =
    ["src/Foo.fst"; "dist/Bar.fsti.checked"; "/opt/fstar/Prims.fst"]);
  assert (List.assoc "dist/Foo.ml" parsed = ["dist/Foo.fst.checked"]);

  let coq_sample = "Theory/A.vo Theory/A.glob: Theory/A.v Theory/B.vo\n" in
  let coq_parsed = Rocq.parse_coqdep coq_sample in
  assert (List.assoc "Theory/A.vo" coq_parsed = ["Theory/A.v"; "Theory/B.vo"]);
  Printf.printf "[PASS] test_dep_parsers\n%!"

let test_env_helpers () =
  let e = Env.inherit_vars ["PATH"] |> Env.set "FOO" "1" |> Env.prepend_path "FOO" "0" in
  assert (Env.get "FOO" e = Some "0:1");
  let e2 = Env.when_os (Env.detect_os ()) (Env.set "MATCHED" "yes") e in
  assert (Env.get "MATCHED" e2 = Some "yes");
  Printf.printf "[PASS] test_env_helpers\n%!"

let test_cli_end_to_end () =
  let dir = Filename.temp_dir "ravel_p4_cli_" "" in
  let build_ml = Filename.concat dir "build.ml" in
  let src_txt = Filename.concat dir "hello.txt" in
  write_file src_txt "ravel-e2e";
  let build_src = String.concat "\n" [
    "open Ravel_kernel";
    "open Ravel_std";
    "let () =";
    "  let reg = Sched.create_registry () in";
    "  let env = Env.inherit_vars [\"PATH\"] in";
    "  Sched.add_rule reg \"all\" (fun () ->";
    "    let s = Effects.read_file \"hello.txt\" in";
    "    List.hd (Effects.exec ~tag:\"echo\" ~env ~inputs:[Artifact.of_file \"hello.txt\"]";
    "      ~outputs:[\"dist/out.txt\"] \"sh\" [\"-c\"; Printf.sprintf \"printf %s! > dist/out.txt\" s]));";
    "  Driver.main reg ~default_target:\"all\"";
  ] in
  write_file build_ml (build_src ^ "\n");
  let ravel_bin = Filename.concat (Sys.getcwd ()) "../bin/main.exe" in
  assert (Sys.file_exists ravel_bin);
  let run_cli args =
    let cmd =
      Printf.sprintf "cd %s && %s --fast %s"
        (Filename.quote dir) (Filename.quote ravel_bin) args
    in
    let rc = Sys.command cmd in
    assert (rc = 0)
  in
  run_cli "dry-run";
  assert (not (Sys.file_exists (Filename.concat dir "dist/out.txt")));
  run_cli "build";
  assert (not (Sys.file_exists (Filename.concat dir "build.cmi")));
  assert (not (Sys.file_exists (Filename.concat dir "build.cmx")));
  assert (not (Sys.file_exists (Filename.concat dir "build.o")));
  assert (not (Sys.file_exists (Filename.concat dir "build.cmo")));
  assert (read_file (Filename.concat dir "dist/out.txt") = "ravel-e2e!");
  run_cli "why";
  run_cli "audit";
  run_cli "stats";
  run_cli "gc --prune";
  Printf.printf "[PASS] test_cli_end_to_end\n%!"

let test_standalone_embedded_sdk () =
  let dir = Filename.temp_dir "ravel_p4_standalone_" "" in
  let bin_dir = Filename.concat dir "isolated_bin" in
  let cache_dir = Filename.concat dir "xdg_cache" in
  let proj_dir = Filename.concat dir "proj" in
  Unix.mkdir bin_dir 0o755;
  Unix.mkdir cache_dir 0o755;
  Unix.mkdir proj_dir 0o755;
  let src_bin = Filename.concat (Sys.getcwd ()) "../bin/main.exe" in
  let dst_bin = Filename.concat bin_dir "ravel" in
  write_file dst_bin (read_file src_bin);
  Unix.chmod dst_bin 0o755;
  write_file (Filename.concat proj_dir "in.txt") "standalone-ok";
  let build_src = String.concat "\n" [
    "open Ravel_kernel";
    "open Ravel_std";
    "let () =";
    "  let reg = Sched.create_registry () in";
    "  let env = Env.inherit_vars [\"PATH\"] in";
    "  Sched.add_rule reg \"all\" (fun () ->";
    "    let s = Effects.read_file \"in.txt\" in";
    "    List.hd (Effects.exec ~tag:\"echo\" ~env ~inputs:[Artifact.of_file \"in.txt\"]";
    "      ~outputs:[\"out.txt\"] \"sh\" [\"-c\"; Printf.sprintf \"printf %s > out.txt\" s]));";
    "  Driver.main reg ~default_target:\"all\"";
  ] in
  write_file (Filename.concat proj_dir "build.ml") (build_src ^ "\n");
  let cmd =
    Printf.sprintf "cd %s && env -u RAVEL_LIB_DIR XDG_CACHE_HOME=%s %s build"
      (Filename.quote proj_dir) (Filename.quote cache_dir) (Filename.quote dst_bin)
  in
  let rc = Sys.command cmd in
  assert (rc = 0);
  assert (read_file (Filename.concat proj_dir "out.txt") = "standalone-ok");
  Printf.printf "[PASS] test_standalone_embedded_sdk\n%!"

let test_cli_help_docs_init_clean () =
  let dir = Filename.temp_dir "ravel_p4_ux_" "" in
  let docs_dir = Filename.concat dir "generated_docs" in
  let ravel_bin = Filename.concat (Sys.getcwd ()) "../bin/main.exe" in
  let run_ok cmd = assert (Sys.command cmd = 0) in
  run_ok (Printf.sprintf "%s --help >/dev/null" (Filename.quote ravel_bin));
  run_ok (Printf.sprintf "%s --version >/dev/null" (Filename.quote ravel_bin));
  run_ok (Printf.sprintf "%s help build >/dev/null" (Filename.quote ravel_bin));
  run_ok (Printf.sprintf "%s docs overview >/dev/null" (Filename.quote ravel_bin));
  run_ok (Printf.sprintf "%s docs --write %s >/dev/null" (Filename.quote ravel_bin) (Filename.quote docs_dir));
  assert (Sys.file_exists (Filename.concat docs_dir "README.md"));
  assert (Sys.file_exists (Filename.concat docs_dir "overview.md"));
  assert (Sys.file_exists (Filename.concat docs_dir "guide.md"));
  assert (Sys.file_exists (Filename.concat docs_dir "api.md"));
  assert (Sys.file_exists (Filename.concat docs_dir "examples.md"));
  run_ok (Printf.sprintf "cd %s && %s init --template bare >/dev/null" (Filename.quote dir) (Filename.quote ravel_bin));
  assert (Sys.file_exists (Filename.concat dir "Ravel.ml"));
  run_ok (Printf.sprintf "cd %s && %s --fast dry-run >/dev/null" (Filename.quote dir) (Filename.quote ravel_bin));
  run_ok (Printf.sprintf "cd %s && %s clean --all >/dev/null" (Filename.quote dir) (Filename.quote ravel_bin));
  assert (not (Sys.file_exists (Filename.concat dir ".ravel")));
  Printf.printf "[PASS] test_cli_help_docs_init_clean\n%!"

let test_exec_filter_out () =
  let dir = Filename.temp_dir "ravel_p4_filter_" "" in
  let state_dir = Filename.concat dir ".ravel" in
  let config = Sched.default_config ~state_dir () in
  let reg = Sched.create_registry () in
  let out = Filename.concat dir "out.txt" in
  assert (Fstar.suppress_krml_warnings "Warning 15: foo is not Low*" = None);
  assert (Fstar.suppress_krml_warnings "real diagnostic" = Some "real diagnostic");
  Sched.add_rule reg "all" (fun () ->
    List.hd (Effects.exec
      ~filter_out:Fstar.suppress_krml_warnings
      ~outputs:[out]
      "sh" ["-c"; Printf.sprintf "echo 'Warning 4: in top-level declaration x' >&2; echo ok > %s" out]));
  let r = Sched.run ~config reg "all" in
  assert (r.execs_run = 1);
  assert (read_file out = "ok\n");
  Printf.printf "[PASS] test_exec_filter_out\n%!"

let test_fstar_tree_and_runtime () =
  let dir = Filename.temp_dir "ravel_p4_fstar_" "" in
  let bin_dir = Filename.concat dir "fstar_pkg/bin" in
  let app_dir = Filename.concat dir "fstar_pkg/lib/fstar/lib/app" in
  let src_dir = Filename.concat dir "src" in
  let cache_dir = Filename.concat dir ".cache" in
  let rt_dir = Filename.concat dir "dist/fstar-runtime" in
  List.iter (fun d -> ignore (Sys.command ("mkdir -p " ^ Filename.quote d))) [bin_dir; app_dir; src_dir; cache_dir];

  (* Mock fstar.exe supporting --dep full and -c *)
  let fake_fstar = Filename.concat bin_dir "fstar.exe" in
  write_file fake_fstar (Printf.sprintf {|#!/bin/sh
if [ "$1" = "--cache_dir" ]; then
  cdir="$2"
fi
for arg in "$@"; do
  if [ "$arg" = "--dep" ]; then
    cat <<EOF
%s/Base.fst.checked: %s/Base.fst %s/Base.fsti
%s/Main.fst.checked: %s/Main.fst %s/Base.fst.checked
EOF
    exit 0
  fi
done
# -c mode: last arg is source
for last in "$@"; do src="$last"; done
mkdir -p %s
echo "checked:$(cat "$src")" > "%s/$(basename "$src").checked"
|} cache_dir src_dir src_dir cache_dir src_dir cache_dir cache_dir cache_dir);
  Unix.chmod fake_fstar 0o755;

  let base_fsti = Filename.concat src_dir "Base.fsti" in
  let base_fst = Filename.concat src_dir "Base.fst" in
  let main_fst = Filename.concat src_dir "Main.fst" in
  write_file base_fsti "val x : int";
  write_file base_fst "let x = 1";
  write_file main_fst "let y = Base.x + 1";

  (* Also place minimal Prims.ml + FStar_Pervasives_Native.ml in fake app_dir and test build_app_runtime if ocamlopt exists *)
  write_file (Filename.concat app_dir "Prims.ml") "let zero = 0\n";

  let env =
    Env.inherit_vars ["PATH"; "TMPDIR"]
    |> Env.prepend_path "PATH" bin_dir
  in
  let reg = Sched.create_registry () in
  Fstar.register_tree reg ~env ~includes:[src_dir] ~cache_dir ~warn_error:"-271" [main_fst];
  Sched.add_rule reg "verify" (fun () -> Effects.need ("fstar:" ^ main_fst));

  let state_dir = Filename.concat dir ".ravel" in
  let config = Sched.default_config ~state_dir () in
  let r1 = Sched.run ~config reg "verify" in
  assert (r1.execs_run = 2);

  (* Edit Base.fst impl ONLY without changing Base.fsti -> Main skips via cutoff,
     while Effects.need "fstar:Base.fst" still yields the fresh Base.fst.checked! *)
  write_file base_fst "let x = 2";
  let r2 = Sched.run ~config reg "verify" in
  assert (r2.execs_run = 1);
  Sched.add_rule reg "need_base" (fun () -> Effects.need ("fstar:" ^ base_fst));
  let rb = Sched.run ~config reg "need_base" in
  assert (read_file rb.artifact.path = "checked:let x = 2\n");

  (* Edit triggers 1 batched --dep; subsequent warm rebuild spawns 0 --dep and 0 execs *)
  let dep_count_file = Filename.concat dir "dep_calls.txt" in
  write_file dep_count_file "";
  let fake_fstar2 = Filename.concat bin_dir "fstar.exe" in
  write_file fake_fstar2 (Printf.sprintf {|#!/bin/sh
for arg in "$@"; do
  if [ "$arg" = "--dep" ]; then
    echo x >> %s
    cat <<EOF
%s/Base.fst.checked: %s/Base.fst %s/Base.fsti
%s/Main.fst.checked: %s/Main.fst %s/Base.fst.checked
EOF
    exit 0
  fi
done
for last in "$@"; do src="$last"; done
mkdir -p %s
echo "checked:$(cat "$src")" > "%s/$(basename "$src").checked"
|} dep_count_file cache_dir src_dir src_dir cache_dir src_dir cache_dir cache_dir cache_dir);
  Unix.chmod fake_fstar2 0o755;
  write_file base_fst "let x = 3";
  let r3 = Sched.run ~config reg "verify" in
  assert (r3.execs_run = 2);
  let after_edit = read_file dep_count_file in
  assert (after_edit = "x\n");
  let r4 = Sched.run ~config reg "verify" in
  assert (r4.execs_run = 0);
  assert (read_file dep_count_file = after_edit);

  (* Verify runtime_app_dir & build_app_runtime if ocamlopt is present *)
  if Sys.command "command -v ocamlopt >/dev/null 2>&1" = 0 then begin
    let rt_reg = Sched.create_registry () in
    Sched.add_rule rt_reg "rt" (fun () ->
      let cmxs = Fstar.build_app_runtime ~env ~packages:[] ~out_dir:rt_dir () in
      assert (List.length cmxs = 1);
      List.hd cmxs);
    let r_rt = Sched.run ~config rt_reg "rt" in
    assert (r_rt.execs_run = 1);
    let r_rt2 = Sched.run ~config rt_reg "rt" in
    assert (r_rt2.execs_run = 0)
  end;
  Printf.printf "[PASS] test_fstar_tree_and_runtime\n%!"

let test_ravel_test_runner () =
  let dir = Filename.temp_dir "ravel_p4_test_cmd_" "" in
  let reg = Sched.create_registry () in

  let out_u = Filename.concat dir "u.stamp" in
  let out_i = Filename.concat dir "i.stamp" in

  Sched.add_test reg ~tags:["unit"] "unit_test" (fun () ->
    List.hd (Effects.exec ~outputs:[out_u] "sh" ["-c"; Printf.sprintf "echo ok > %s" out_u]));
  Sched.add_test reg ~tags:["integration"] "integ_test" (fun () ->
    List.hd (Effects.exec ~outputs:[out_i] "sh" ["-c"; Printf.sprintf "echo ok > %s" out_i]));

  let tests = Sched.list_tests reg in
  assert (List.length tests = 2);
  assert (List.exists (fun (t : Sched.test_entry) -> t.test_name = "unit_test" && t.test_tags = ["unit"]) tests);

  let proj_dir = Filename.concat dir "proj" in
  Unix.mkdir proj_dir 0o755;
  let ravel_ml = Filename.concat proj_dir "Ravel.ml" in
  let src_txt = Filename.concat proj_dir "code.txt" in
  write_file src_txt "val test_v = 1";

  let test_body = String.concat "\n" [
    "open Ravel_kernel";
    "open Ravel_std";
    "let () =";
    "  let reg = Sched.create_registry () in";
    "  let env = Env.inherit_vars [\"PATH\"] in";
    "  Sched.add_test reg ~tags:[\"unit\"] \"lexer_test\" (fun () ->";
    "    let s = Effects.read_file \"code.txt\" in";
    "    List.hd (Effects.exec ~tag:\"test\" ~env ~inputs:[Artifact.of_file \"code.txt\"]";
    "      ~outputs:[\"dist/.t1\"] \"sh\" [\"-c\"; Printf.sprintf \"echo %s > dist/.t1\" s]));";
    "  Sched.add_test reg ~tags:[\"integ\"] \"e2e_test\" (fun () ->";
    "    List.hd (Effects.exec ~tag:\"test\" ~env ~outputs:[\"dist/.t2\"] \"sh\" [\"-c\"; \"echo ok > dist/.t2\"]));";
    "  Driver.main reg ~default_target:\"lexer_test\"";
  ] in
  write_file ravel_ml (test_body ^ "\n");

  let ravel_bin = Filename.concat (Sys.getcwd ()) "../bin/main.exe" in
  let run_cmd cmd = Sys.command (Printf.sprintf "cd %s && %s --fast %s" (Filename.quote proj_dir) (Filename.quote ravel_bin) cmd) in

  assert (run_cmd "test --list" = 0);
  assert (run_cmd "test" = 0);
  assert (run_cmd "test unit" = 0);
  assert (run_cmd "test integ" = 0);
  assert (run_cmd "test nonexistent" <> 0);
  Printf.printf "[PASS] test_ravel_test_runner\n%!"


let test_ocamldep_and_parallel_tests () =
  let sample = "src/a.ml: Base Util\nsrc/b.mli: Base\n" in
  let parsed = Ocaml.parse_ocamldep sample in
  assert (List.assoc "src/a.ml" parsed = ["Base"; "Util"]);
  assert (List.assoc "src/b.mli" parsed = ["Base"]);

  let dir = Filename.temp_dir "ravel_p4_partest_" "" in
  let ravel_ml = Filename.concat dir "Ravel.ml" in
  let body = String.concat "\n" [
    "open Ravel_kernel";
    "open Ravel_std";
    "let () =";
    "  let reg = Sched.create_registry () in";
    "  let env = Env.inherit_vars [\"PATH\"] in";
    "  Sched.add_test reg \"t1\" (fun () ->";
    "    List.hd (Effects.exec ~tag:\"test\" ~env ~outputs:[\"dist/t1.ok\"] \"sh\" [\"-c\"; \"sleep 0.25 && echo 1 > dist/t1.ok\"]));";
    "  Sched.add_test reg \"t2\" (fun () ->";
    "    List.hd (Effects.exec ~tag:\"test\" ~env ~outputs:[\"dist/t2.ok\"] \"sh\" [\"-c\"; \"sleep 0.25 && echo 2 > dist/t2.ok\"]));";
    "  Driver.main reg ~default_target:\"test:t1\"";
  ] in
  write_file ravel_ml (body ^ "\n");
  let ravel_bin = Filename.concat (Sys.getcwd ()) "../bin/main.exe" in
  (* Precompile Ravel.ml first so timing only measures parallel test execution *)
  assert (Sys.command (Printf.sprintf "cd %s && %s --fast test --list >/dev/null" (Filename.quote dir) (Filename.quote ravel_bin)) = 0);
  let t0 = Unix.gettimeofday () in
  assert (Sys.command (Printf.sprintf "cd %s && %s --fast --no-shared-cas test >/dev/null" (Filename.quote dir) (Filename.quote ravel_bin)) = 0);
  let dt = Unix.gettimeofday () -. t0 in
  assert (dt < 0.45);
  Printf.printf "[PASS] test_ocamldep_and_parallel_tests (%.2fs)\n%!" dt


let test_stripped_link_flags () =
  let reg = Sched.create_registry () in
  let dummy = Artifact.virtual_ "Mod.cmx" [] in
  Sched.add_rule reg "bin" (fun () ->
    Ocaml.link_opt ~out:"dist/app" [dummy]);
  Sched.add_rule reg "bin_debug" (fun () ->
    Ocaml.link_opt ~strip:false ~out:"dist/app_dbg" [dummy]);
  let s1 = List.hd (Handlers.dry_run reg "bin") in
  let s2 = List.hd (Handlers.dry_run reg "bin_debug") in
  assert (List.mem "-s" s1.args);
  assert (not (List.mem "-s" s2.args));
  Printf.printf "[PASS] test_stripped_link_flags\n%!"


let test_failing_smt2_capture () =
  let dir = Filename.temp_dir "ravel_p4_smt2_" "" in
  let state_dir = Filename.concat dir ".ravel" in
  let config = Sched.default_config ~state_dir () in
  let out_f = Filename.concat dir "Fail.fst.checked" in
  let reg = Sched.create_registry () in
  Sched.add_rule reg "bad" (fun () ->
    List.hd (Effects.exec ~tag:"fstar" ~cwd:dir ~outputs:[out_f] "sh"
      ["-c"; "echo '(assert false)' > failedQueries-Bad-1.smt2; echo '{\"msg\":[\"Assertion failed\"],\"level\":\"Error\",\"number\":19}' >&2; exit 1"]));
  let captured =
    try ignore (Sched.run ~config ~shared_dir:None reg "bad"); ""
    with Sched.Exec_failed { stderr; _ } -> stderr
  in
  assert (Driver.contains_sub captured "RAVEL_SMT2:");
  assert (not (Sys.file_exists (Filename.concat dir "failedQueries-Bad-1.smt2")));
  assert (Sys.file_exists (Filename.concat (Filename.concat state_dir "failures") "failedQueries-Bad-1.smt2"));
  Printf.printf "[PASS] test_failing_smt2_capture\n%!"


let test_extract_ocaml_entries_and_outputs () =
  let dir = Filename.temp_dir "ravel_p4_ext_" "" in
  let a_fst = Filename.concat dir "A.fst" in
  let b_fst = Filename.concat dir "B.fst" in
  let b_chk = Filename.concat dir "B.fst.checked" in
  let out_dir = Filename.concat dir "out" in
  write_file a_fst "module A\nlet x = 1\n";
  write_file b_fst "module B\nlet y = A.x\n";
  write_file b_chk "checked";
  let reg = Sched.create_registry () in
  Sched.add_rule reg "ext" (fun () ->
    Fstar.extract_ocaml
      ~entries:[a_fst; b_fst]
      ~inputs:[Artifact.of_file b_chk]
      ~out_dir
      ~out_file:"Custard.ml"
      b_fst);
  let specs = Handlers.dry_run reg "ext" in
  assert (List.length specs = 1);
  let sp = List.hd specs in
  assert (List.mem "--already_cached" sp.args);
  assert (List.mem "*" sp.args);
  assert (List.mem b_fst sp.args);
  assert (not (List.mem a_fst sp.args));
  assert (sp.outputs = [Filename.concat out_dir "Custard.ml"]);
  Printf.printf "[PASS] test_extract_ocaml_entries_and_outputs\n%!"

let test_fstar_query_stats_profiling () =
  Fstar.init ();
  let dir = Filename.temp_dir "ravel_p4_qstats_" "" in
  let state_dir = Filename.concat dir ".ravel" in
  let config = Sched.default_config ~state_dir () in
  let cfg_file = Filename.concat dir "ms.cfg" in
  let out_f = Filename.concat dir "Mod.fst.checked" in
  write_file cfg_file "150";
  let reg = Sched.create_registry () in
  Sched.add_rule reg "verify_mod" (fun () ->
    let ms = String.trim (Effects.read_file cfg_file) in
    List.hd (Effects.exec ~tag:"fstar" ~inputs:[Artifact.of_file cfg_file] ~outputs:[out_f] "sh"
      ["-c"; Printf.sprintf
        "echo '(Mod.fst(10,0-12,0)) Query-stats (Mod.fast_lemma, 1) goal 1 succeeded in 0.02 seconds with fuel 2 and ifuel 1 and rlimit 5 (used rlimit 4.250)'; echo '(Mod.slow_vc, 2)\tsucceeded in %s milliseconds with fuel 4 and ifuel 2 and rlimit 5000000'; echo ok > %s"
        ms out_f]));
  ignore (Sched.run ~config ~shared_dir:None reg "verify_mod");
  let q1 = Fstar.perf_queries ~state_dir "verify_mod" in
  assert (q1.total_queries = 2);
  assert (q1.total_z3_ms = 170);
  let brittle = Fstar.perf_queries ~state_dir ~sort:`Rlimit "verify_mod" in
  assert ((List.hd brittle.queries).q_stat.q_name = "Mod.fast_lemma");
  assert ((List.hd brittle.queries).q_stat.q_used_rlimit_milli = 4250);
  assert ((List.hd q1.queries).q_stat.q_name = "Mod.slow_vc");
  assert ((List.hd q1.queries).q_stat.q_fuel = 4);
  assert ((List.hd q1.queries).q_stat.q_used_hints = false);
  ignore (Trace.save_baseline state_dir);
  write_file cfg_file "450";
  ignore (Sched.run ~config ~shared_dir:None reg "verify_mod");
  let q2 = Fstar.perf_queries ~state_dir ~filter:"slow" "verify_mod" in
  assert (q2.total_queries = 1);
  assert q2.has_baseline;
  let top = List.hd q2.queries in
  assert (Option.get top.q_base_ms = 150);
  assert (Option.get top.q_pct_ms >= 150.0);
  Printf.printf "[PASS] test_fstar_query_stats_profiling\n%!"

let test_fstar_timing_and_stats_parsers () =
  let sample = String.concat "\n" [
    "Causm.EmitPulse.emit_expr, profiled FStarC.TypeChecker.Tc.process_one_decl:   2 ms";
    "Causm.EmitPulse.emit_expr, profiled FStarC.TypeChecker.Tc.process_one_decl:   3343 ms";
    "Causm.EmitPulse.emit_pulse_type, profiled FStarC.TypeChecker.Tc.process_one_decl:  438 ms";
    "Verified module: Causm.EmitPulse";
    "Stats:";
    "                    key     calls      tree     point       exn";
    "            tc_one_file         1   6800 ms   2100 ms      0 ms";
    "              norm_term    481186   6190 ms   6190 ms      0 ms";
    "  Solver.encode_and_ask        18   3447 ms   3336 ms      0 ms";
  ] in
  let decls = Fstar.parse_timing sample in
  assert (List.length decls = 2);
  assert ((List.hd decls).decl_name = "Causm.EmitPulse.emit_expr");
  assert ((List.hd decls).decl_ms = 3345);
  let phases = Fstar.parse_stats sample in
  assert (List.length phases = 3);
  assert ((List.hd phases).phase_key = "tc_one_file");
  assert ((List.find (fun (p : Fstar.phase_stat) -> p.phase_key = "norm_term") phases).phase_calls = 481186);
  Printf.printf "[PASS] test_fstar_timing_and_stats_parsers\n%!"

let test_quake_stability_sweep () =
  let dir = Filename.temp_dir "ravel_p4_quake_" "" in
  let state_dir = Filename.concat dir ".ravel" in
  let config = Sched.default_config ~state_dir () in
  let src_ok = Filename.concat dir "Stable.fst" in
  let out_ok = Filename.concat dir "Stable.fst.checked" in
  let fake_fstar = Filename.concat dir "fake_fstar.sh" in
  write_file src_ok "module Stable\nlet x = 1\n";
  write_file out_ok "cached";
  write_file fake_fstar {|#!/bin/sh
seed=0
fail_on=0
while [ $# -gt 0 ]; do
  case "$1" in
    --z3seed) seed="$2"; shift 2 ;;
    --fail-seed) fail_on="$2"; shift 2 ;;
    *) shift ;;
  esac
done
if [ "$seed" = "$fail_on" ]; then
  echo '{"msg":["Assertion failed on seed"],"level":"Error","number":19}' >&2
  exit 1
fi
echo "(Stable.fst(2,0-2,9)) Query-stats (Stable.x, 1) goal 1 succeeded in 0.03 seconds with fuel 2 and ifuel 1 and rlimit 5 (used rlimit 1.250)"
exit 0
|};
  Unix.chmod fake_fstar 0o755;
  let reg = Sched.create_registry () in
  Sched.add_rule reg "stable" (fun () ->
    List.hd (Effects.exec ~tag:"fstar" ~inputs:[Artifact.of_file src_ok] ~outputs:[out_ok]
      fake_fstar ["-c"; src_ok]));
  Sched.add_rule reg "flaky" (fun () ->
    List.hd (Effects.exec ~tag:"fstar" ~inputs:[Artifact.of_file src_ok] ~outputs:[out_ok]
      fake_fstar ["--fail-seed"; "2"; "-c"; src_ok]));
  let rep1 = Fstar.quake ~config ~runs:3 ~start_seed:1 reg ~target:"stable" ~query:"Stable" in
  assert (rep1.quake_passed = 3 && rep1.quake_total = 3);
  assert (List.for_all (fun (r : Fstar.quake_run) -> r.q_max_rlimit_pct >= 24.0) rep1.quake_runs);
  let rep2 = Fstar.quake ~config ~runs:3 ~start_seed:1 reg ~target:"flaky" ~query:"Stable" in
  assert (rep2.quake_passed = 2 && rep2.quake_total = 3);
  let f2 = List.find (fun (r : Fstar.quake_run) -> r.q_seed = 2) rep2.quake_runs in
  assert (not f2.q_passed);
  assert (Driver.contains_sub f2.q_error "Assertion failed");
  Printf.printf "[PASS] test_quake_stability_sweep\n%!"

let test_trust_report () =
  let dir = Filename.temp_dir "ravel_p3_trust_" "" in
  let clean_fst = Filename.concat dir "Clean.fst" in
  let hole_fst = Filename.concat dir "Hole.fst" in
  let bridge_ml = Filename.concat dir "bridge.ml" in
  write_file clean_fst "module Clean\n(* admit () in comment must be ignored *)\n// assume val x : int\nlet ok = \"admit ()\"\n";
  write_file hole_fst "module Hole\nassume val secret : int\nlet bad () = admit ()\n";
  write_file bridge_ml "let raw = 1\n";

  let reg = Sched.create_registry () in
  Sched.add_rule reg "clean_target" (fun () ->
    let _ = Effects.read_file clean_fst in
    List.hd (Effects.exec ~tag:"fstar" ~inputs:[Artifact.of_file clean_fst]
      ~outputs:[Filename.concat dir "Clean.fst.checked"] "fstar.exe" ["-c"; clean_fst]));
  Sched.add_rule reg "hole_target" (fun () ->
    let _ = Effects.read_file hole_fst in
    let _ = Effects.read_file bridge_ml in
    List.hd (Effects.exec ~tag:"fstar" ~inputs:[Artifact.of_file hole_fst; Artifact.of_file bridge_ml]
      ~outputs:[Filename.concat dir "Hole.fst.checked"] "fstar.exe" ["--lax"; "--unsafe_tactic_exec"; "-c"; hole_fst]));

  let rep_clean = Handlers.trust reg "clean_target" in
  assert (List.length rep_clean.verified_files = 1);
  assert (rep_clean.proof_holes = []);
  assert (rep_clean.flag_holes = []);

  let rep_hole = Handlers.trust reg "hole_target" in
  assert (List.length rep_hole.proof_holes = 2);
  assert (List.length rep_hole.flag_holes = 2);
  assert (rep_hole.approved_holes = []);

  Sched.allow_trust reg ~reason:"Approved test axiom" hole_fst;
  let rep_app = Handlers.trust reg "hole_target" in
  assert (rep_app.proof_holes = []);
  assert (List.length rep_app.approved_holes = 2);
  assert (List.length rep_app.flag_holes = 2);
  Printf.printf "[PASS] test_trust_report\n%!"


let test_std_ergonomic_helpers () =
  Unix.putenv "RAVEL_TEST_FOO_PID" "9999";
  Unix.putenv "RAVEL_KEEP_VAR" "ok";
  let e = Env.sanitized () in
  assert (Env.get "PWD" e = None);
  assert (Env.get "SHLVL" e = None);
  assert (Env.get "RAVEL_TEST_FOO_PID" e = None);
  assert (Env.get "RAVEL_KEEP_VAR" e = Some "ok");
  let dir = Filename.temp_dir "ravel_p4_erg_" "" in
  let bin_dir = Filename.concat dir "fstar_pkg/bin" in
  let app_dir = Filename.concat dir "fstar_pkg/lib/fstar/lib/app" in
  let src_dir = Filename.concat dir "src" in
  let cache_dir = Filename.concat dir ".cache" in
  List.iter (fun d -> ignore (Sys.command ("mkdir -p " ^ Filename.quote d))) [bin_dir; app_dir; src_dir; cache_dir];
  write_file (Filename.concat app_dir "Prims.ml") "let zero = 0\n";
  let main_fst = Filename.concat src_dir "Main.fst" in
  write_file main_fst "module Main\nlet main = 0\n";
  let fake_fstar = Filename.concat bin_dir "fstar.exe" in
  write_file fake_fstar (Printf.sprintf {|#!/bin/sh
for arg in "$@"; do
  if [ "$arg" = "--dep" ]; then
    echo "%s/Main.fst.checked: %s/Main.fst"
    exit 0
  fi
done
exit 0
|} cache_dir src_dir);
  Unix.chmod fake_fstar 0o755;
  let env = Env.inherit_vars ["PATH"; "TMPDIR"] |> Env.prepend_path "PATH" bin_dir in
  let reg = Sched.create_registry () in
  Fstar.register_tree reg ~env ~includes:[src_dir] ~cache_dir [main_fst];
  Sched.add_rule reg "exe" (fun () ->
    Fstar.build_ocaml_exe
      ~env ~includes:[src_dir] ~cache_dir ~packages:[]
      ~build_dir:(Filename.concat dir "build")
      ~runtime_dir:(Filename.concat dir "rt")
      ~roots:[main_fst]
      ~out:(Filename.concat dir "app")
      main_fst);
  let specs = Handlers.dry_run reg "exe" in
  let tags = List.map (fun (sp : Effects.exec_spec) -> sp.tag) specs in
  assert (List.mem "fstar" tags);
  assert (List.mem "fstar-ocaml" tags);
  assert (List.mem "ocamlopt" tags);
  assert (List.mem "ocamlopt-link" tags);
  Printf.printf "[PASS] test_std_ergonomic_helpers\n%!"

let test_cadical_stdlib () =
  (* 1. DIMACS formatting test *)
  let clauses = [[1; -2]; [-1; 2]; [-1; -2]; [1; 2]] in
  let d_str = Cadical.dimacs ~num_vars:2 clauses in
  assert (String.starts_with ~prefix:"p cnf 2 4\n" d_str);
  assert (Driver.contains_sub d_str "1 -2 0\n");

  let dir = Filename.temp_dir "ravel_p4_cadical_" "" in
  let cnf_file = Filename.concat dir "unsat.cnf" in
  Cadical.write_dimacs ~path:cnf_file ~num_vars:2 clauses;
  assert (Sys.file_exists cnf_file);

  (* 2. Mock CaDiCaL test verifying exit 20 (UNSAT) maps to exit 0 and caches LRAT *)
  let bin_dir = Filename.concat dir "bin" in
  ignore (Sys.command ("mkdir -p " ^ Filename.quote bin_dir));
  let mock_cadical = Filename.concat bin_dir "cadical" in
  write_file mock_cadical {|#!/bin/sh
for last in "$@"; do out="$last"; done
printf '1 1 0 0\n2 0 1 0\n' > "$out"
exit 20
|};
  Unix.chmod mock_cadical 0o755;

  let env =
    Env.inherit_vars ["PATH"; "TMPDIR"]
    |> Env.prepend_path "PATH" bin_dir
  in
  let reg = Sched.create_registry () in
  let lrat_out = Filename.concat dir "proof.lrat" in
  Sched.add_rule reg "prove" (fun () ->
    Cadical.prove_unsat ~env ~cadical:"cadical" ~out_lrat:lrat_out cnf_file);

  let state_dir = Filename.concat dir ".ravel" in
  let config = Sched.default_config ~state_dir () in
  let r1 = Sched.run ~config reg "prove" in
  assert (r1.execs_run = 1);
  assert (Sys.file_exists lrat_out);
  assert (read_file lrat_out = "1 1 0 0\n2 0 1 0\n");

  (* Dry-run must invoke cadical directly (not sh -c) with ok_codes=[20] *)
  let specs = Handlers.dry_run reg "prove" in
  assert (List.length specs = 1);
  let sp = List.hd specs in
  assert (Filename.basename sp.prog = "cadical");
  assert (sp.ok_codes = [20]);

  (* Warm rebuild must be cached (0 execs) *)
  let r2 = Sched.run ~config reg "prove" in
  assert (r2.execs_run = 0);

  (* Upgrading the cadical binary must invalidate the exec cache *)
  write_file mock_cadical {|#!/bin/sh
for last in "$@"; do out="$last"; done
printf '1 1 0 0\n2 0 1 0\n3 0 0\n' > "$out"
exit 20
|};
  Unix.chmod mock_cadical 0o755;
  let r3 = Sched.run ~config reg "prove" in
  assert (r3.execs_run = 1);

  (* Model extraction test *)
  assert (Cadical.extract_model "s SATISFIABLE\nv 1 -2 3 0\n" = [1; -2; 3]);

  (* 3. If real CaDiCaL is installed on the host, test live solve + live prove_unsat *)
  if Sys.command "command -v cadical >/dev/null 2>&1" = 0 then begin
    let (st_unsat, _, _) = Cadical.solve cnf_file in
    assert (st_unsat = Cadical.Unsat);
    let sat_cnf = Filename.concat dir "sat.cnf" in
    Cadical.write_dimacs ~path:sat_cnf ~num_vars:1 [[1]];
    let (st_sat, _, _) = Cadical.solve sat_cnf in
    assert (st_sat = Cadical.Sat)
  end;
  (* 4. prove_clauses writes CNF in-process (no sh -c cat) and caches LRAT *)
  let clauses_file = Filename.concat dir "clauses.txt" in
  write_file clauses_file "v1";
  let cnf_gen = Filename.concat dir "inprocess.cnf" in
  let lrat_gen = Filename.concat dir "inprocess.lrat" in
  let mk_clause_reg () =
    let r = Sched.create_registry () in
    Sched.add_rule r "prove_clauses" (fun () ->
      let ver = Effects.read_file clauses_file in
      let cls = if ver = "v1" then [[1; -2]; [-1; 2]; [-1; -2]; [1; 2]] else [[1]; [-1]] in
      Cadical.prove_clauses ~env ~out_cnf:cnf_gen ~out_lrat:lrat_gen cls);
    r
  in
  let rc1 = Sched.run ~config ~shared_dir:None (mk_clause_reg ()) "prove_clauses" in
  assert (rc1.execs_run = 1);
  assert (Sys.file_exists cnf_gen);
  assert (String.starts_with ~prefix:"p cnf 2 4\n" (read_file cnf_gen));
  let rc2 = Sched.run ~config ~shared_dir:None (mk_clause_reg ()) "prove_clauses" in
  assert (rc2.execs_run = 0);
  Unix.unlink lrat_gen;
  let rc3 = Sched.run ~config ~shared_dir:None (mk_clause_reg ()) "prove_clauses" in
  assert (rc3.execs_run = 0);
  assert (Sys.file_exists lrat_gen);
  write_file clauses_file "v2";
  let rc4 = Sched.run ~config ~shared_dir:None (mk_clause_reg ()) "prove_clauses" in
  assert (rc4.execs_run = 1);
  assert (String.starts_with ~prefix:"p cnf 1 2\n" (read_file cnf_gen));

  Printf.printf "[PASS] test_cadical_stdlib\n%!"

let test_fs_stdlib () =
  let dir = Filename.temp_dir "ravel_p4_fs_" "" in
  let sub_a = Filename.concat dir "sub_a" in
  let sub_b = Filename.concat dir "sub_b" in
  Fs.mkdir_p sub_a;
  Fs.mkdir_p sub_b;
  Fs.write_file (Filename.concat dir "top.txt") "t";
  Fs.write_file (Filename.concat sub_a "one.csm") "1";
  Fs.write_file (Filename.concat sub_a "skip.csm") "skip";
  Fs.write_file (Filename.concat sub_b "two.csm") "2";
  Fs.write_file (Filename.concat dir "mods.txt") "# comment\n  foo.csm \n\nbar.csm\n";

  assert (Fs.subdirs ~exclude:["sub_b"] dir = [sub_a]);
  let found = Fs.glob ~recursive:true ~ext:".csm" ~exclude:["skip.csm"] dir in
  assert (found = [Filename.concat sub_a "one.csm"; Filename.concat sub_b "two.csm"]);

  let state_dir = Filename.concat dir ".ravel" in
  let config = Sched.default_config ~state_dir () in
  let out_list = Filename.concat dir "list.txt" in
  let out_lines = Filename.concat dir "lines.txt" in
  let mk_reg () =
    let reg = Sched.create_registry () in
    Sched.add_rule reg "glob_rule" (fun () ->
      let inps = Fs.glob_inputs ~recursive:true ~ext:".csm" ~exclude:["skip.csm"] dir in
      let names = List.map (fun (a : Artifact.t) -> Filename.basename a.path) inps in
      Effects.exec1 ~tag:"glob" ~inputs:inps ~out:out_list "sh"
        ["-c"; Printf.sprintf "printf '%%s' %s > %s"
          (Filename.quote (String.concat "," names)) (Filename.quote out_list)]);
    Sched.add_rule reg "lines_rule" (fun () ->
      let lines = Fs.read_lines ~skip_comments:true (Filename.concat dir "mods.txt") in
      Effects.exec1 ~tag:"lines" ~out:out_lines "sh"
        ["-c"; Printf.sprintf "printf '%%s' %s > %s"
          (Filename.quote (String.concat "," lines)) (Filename.quote out_lines)]);
    reg
  in
  let r1 = Sched.run ~config ~shared_dir:None (mk_reg ()) "glob_rule" in
  assert (r1.execs_run = 1);
  assert (read_file out_list = "one.csm,two.csm");
  let r2 = Sched.run ~config ~shared_dir:None (mk_reg ()) "glob_rule" in
  assert (r2.execs_run = 0);
  Fs.write_file (Filename.concat sub_b "three.csm") "3";
  let r3 = Sched.run ~config ~shared_dir:None (mk_reg ()) "glob_rule" in
  assert (r3.execs_run = 1);
  assert (read_file out_list = "one.csm,three.csm,two.csm");

  let rl1 = Sched.run ~config ~shared_dir:None (mk_reg ()) "lines_rule" in
  assert (rl1.execs_run = 1);
  assert (read_file out_lines = "foo.csm,bar.csm");
  let rl2 = Sched.run ~config ~shared_dir:None (mk_reg ()) "lines_rule" in
  assert (rl2.execs_run = 0);
  Fs.write_file (Filename.concat dir "mods.txt") "baz.csm\n";
  let rl3 = Sched.run ~config ~shared_dir:None (mk_reg ()) "lines_rule" in
  assert (rl3.execs_run = 1);
  assert (read_file out_lines = "baz.csm");
  Printf.printf "[PASS] test_fs_stdlib\n%!"

let test_fstar_krml_helpers () =
  assert (Fstar.inc_flags ["a"; "b"] = ["--include"; "a"; "--include"; "b"]);
  let dir = Filename.temp_dir "ravel_p4_krml_" "" in
  let bin_dir = Filename.concat dir "bin" in
  let out_dir = Filename.concat dir "c_out" in
  let inc_dir = Filename.concat dir "krml_inc" in
  let lib_dir = Filename.concat dir "krmllib" in
  let locate_count = Filename.concat dir "locate.count" in
  Fs.mkdir_p bin_dir;
  Fs.mkdir_p inc_dir;
  Fs.mkdir_p (Filename.concat lib_dir "dist/minimal");
  Fs.write_file locate_count "";

  let src_fst = Filename.concat dir "Mod.fst" in
  Fs.write_file src_fst "module Mod\nlet f x = x\n";

  let fake_fstar = Filename.concat bin_dir "fstar.exe" in
  Fs.write_file fake_fstar {|#!/bin/sh
odir="."
while [ $# -gt 0 ]; do
  case "$1" in
    --odir) odir="$2"; shift 2 ;;
    *) shift ;;
  esac
done
mkdir -p "$odir"
echo "krml-ir" > "$odir/Custard.krml"
|};
  Unix.chmod fake_fstar 0o755;

  let fake_krml = Filename.concat bin_dir "krml" in
  Fs.write_file fake_krml (Printf.sprintf {|#!/bin/sh
if [ "$1" = "-locate-include" ]; then
  echo x >> %s
  echo %s
  exit 0
elif [ "$1" = "-locate-krmllib" ]; then
  echo %s
  exit 0
fi
tmpdir="."
while [ $# -gt 0 ]; do
  case "$1" in
    -tmpdir) tmpdir="$2"; shift 2 ;;
    *) shift ;;
  esac
done
mkdir -p "$tmpdir"
echo "int main(void) { return 0; }" > "$tmpdir/Custard.c"
|} (Filename.quote locate_count) (Filename.quote inc_dir) (Filename.quote lib_dir));
  Unix.chmod fake_krml 0o755;

  let env = Env.inherit_vars ["PATH"; "TMPDIR"] |> Env.prepend_path "PATH" bin_dir in
  let state_dir = Filename.concat dir ".ravel" in
  let config = Sched.default_config ~state_dir () in
  let reg = Sched.create_registry () in
  Sched.add_rule reg "c_code" (fun () ->
    let dirs = Fstar.krml_include_dirs ~env () in
    assert (dirs = [inc_dir; Filename.concat lib_dir "dist/minimal"]);
    Fstar.extract_c ~env ~out_dir ~out_file:"Custard.krml"
      ~krml_flags:["-skip-extraction"] src_fst);
  let r1 = Sched.run ~config ~shared_dir:None reg "c_code" in
  assert (r1.execs_run = 2);
  assert (Sys.file_exists (Filename.concat out_dir "Custard.c"));
  assert (read_file locate_count = "x\n");
  let r2 = Sched.run ~config ~shared_dir:None reg "c_code" in
  assert (r2.execs_run = 0);
  assert (read_file locate_count = "x\n");
  Printf.printf "[PASS] test_fstar_krml_helpers\n%!"

let test_cargo_stdlib () =
  let dir = Filename.temp_dir "ravel_p4_cargo_" "" in
  let bin_dir = Filename.concat dir "bin" in
  let crate_dir = Filename.concat dir "driver" in
  let src_dir = Filename.concat crate_dir "src" in
  let out_bin = Filename.concat dir "dist/mytool" in
  Fs.mkdir_p bin_dir;
  Fs.mkdir_p src_dir;
  Fs.write_file (Filename.concat crate_dir "Cargo.toml") "[package]\nname=\"mytool\"\n";
  Fs.write_file (Filename.concat src_dir "main.rs") "fn main() {}\n";

  let fake_cargo = Filename.concat bin_dir "cargo" in
  Fs.write_file fake_cargo (Printf.sprintf {|#!/bin/sh
sub="$1"
if [ "$sub" = "build" ]; then
  mkdir -p %s
  echo "#!/bin/sh" > %s
  echo "echo ok" >> %s
  chmod +x %s
  exit 0
elif [ "$sub" = "test" ]; then
  exit 0
fi
exit 1
|}
    (Filename.quote (Filename.concat crate_dir "target/release"))
    (Filename.quote (Filename.concat crate_dir "target/release/mytool"))
    (Filename.quote (Filename.concat crate_dir "target/release/mytool"))
    (Filename.quote (Filename.concat crate_dir "target/release/mytool")));
  Unix.chmod fake_cargo 0o755;

  let env = Env.inherit_vars ["PATH"; "TMPDIR"] |> Env.prepend_path "PATH" bin_dir in
  let state_dir = Filename.concat dir ".ravel" in
  let config = Sched.default_config ~state_dir () in
  let mk_reg () =
    let r = Sched.create_registry () in
    Sched.add_rule r "bin" (fun () ->
      Cargo.build ~env ~bin:"mytool" ~out:out_bin crate_dir);
    Sched.add_test r ~tags:["rust"] "cargo_t" (fun () ->
      Cargo.test ~env crate_dir);
    r
  in
  let r1 = Sched.run ~config ~shared_dir:None (mk_reg ()) "bin" in
  assert (r1.execs_run = 1);
  assert (Sys.file_exists out_bin);
  let r2 = Sched.run ~config ~shared_dir:None (mk_reg ()) "bin" in
  assert (r2.execs_run = 0);
  Fs.write_file (Filename.concat src_dir "extra.rs") "pub fn x() {}\n";
  let r3 = Sched.run ~config ~shared_dir:None (mk_reg ()) "bin" in
  assert (r3.execs_run = 1);
  Unix.unlink out_bin;
  let r4 = Sched.run ~config ~shared_dir:None (mk_reg ()) "bin" in
  assert (r4.execs_run = 0);
  assert (Sys.file_exists out_bin);

  let rt1 = Sched.run ~config ~shared_dir:None (mk_reg ()) "test:cargo_t" in
  assert (rt1.execs_run = 1);
  assert (rt1.artifact.kind = Artifact.Virtual);
  let rt2 = Sched.run ~config ~shared_dir:None (mk_reg ()) "test:cargo_t" in
  assert (rt2.execs_run = 0);
  Printf.printf "[PASS] test_cargo_stdlib\n%!"

let test_ravel_test_fstar_diag_rendering () =
  let dir = Filename.temp_dir "ravel_p4_test_diag_" "" in
  let src_fst = Filename.concat dir "Stateful.fst" in
  let fake_fstar = Filename.concat dir "fake_fstar.sh" in
  let ravel_ml = Filename.concat dir "Ravel.ml" in
  write_file src_fst "module Stateful\nlet ok = 1\nlet bad = (\n";
  write_file fake_fstar (Printf.sprintf {|#!/bin/sh
echo '{"msg":["Syntax error"],"level":"Error","range":{"def":{"file_name":%S,"start_pos":{"line":3,"col":10},"end_pos":{"line":3,"col":11}},"use":{"file_name":%S,"start_pos":{"line":3,"col":10},"end_pos":{"line":3,"col":11}}},"number":168,"ctx":[]}' >&2
echo '1 error was reported (see above)' >&2
exit 1
|} src_fst src_fst);
  Unix.chmod fake_fstar 0o755;

  let body = String.concat "\n" [
    "open Ravel_kernel";
    "open Ravel_std";
    "let () =";
    "  Fstar.init ();";
    "  let reg = Sched.create_registry () in";
    "  let env = Env.inherit_vars [\"PATH\"] in";
    "  Sched.add_test reg \"pass_t\" (fun () ->";
    "    Effects.exec1 ~tag:\"test\" ~env ~out:\"dist/pass.ok\" \"sh\" [\"-c\"; \"echo ok > dist/pass.ok\"]);";
    "  Sched.add_test reg \"fail_t\" (fun () ->";
    Printf.sprintf "    Effects.exec1 ~tag:\"fstar\" ~env ~inputs:[Artifact.of_file %S] ~out:\"dist/Stateful.fst.checked\" %S [\"-c\"; %S]);"
      src_fst fake_fstar src_fst;
    "  Driver.main reg ~default_target:\"fail_t\"";
  ] in
  write_file ravel_ml (body ^ "\n");

  let ravel_bin = Filename.concat (Sys.getcwd ()) "../bin/main.exe" in
  let run_capture_fail log_name args =
    let log_path = Filename.concat dir log_name in
    let cmd =
      Printf.sprintf "cd %s && NO_COLOR=1 %s --fast --no-shared-cas %s > %s 2>&1"
        (Filename.quote dir) (Filename.quote ravel_bin) args (Filename.quote log_path)
    in
    let rc = Sys.command cmd in
    assert (rc <> 0);
    read_file log_path
  in

  let out_multi = run_capture_fail "multi.log" "test -v" in
  assert (Driver.contains_sub out_multi "error[E168]: Syntax error");
  assert (Driver.contains_sub out_multi "Stateful.fst:3:10");
  assert (not (Driver.contains_sub out_multi "{\"msg\""));

  let out_single = run_capture_fail "single.log" "test fail_t -v" in
  assert (Driver.contains_sub out_single "error[E168]: Syntax error");
  assert (Driver.contains_sub out_single "Stateful.fst:3:10");
  assert (not (Driver.contains_sub out_single "{\"msg\""));

  let out_single_norm = run_capture_fail "single_norm.log" "test fail_t" in
  assert (Driver.contains_sub out_single_norm "error[E168]: Syntax error");
  assert (Driver.contains_sub out_single_norm "Stateful.fst:3:10");
  assert (not (Driver.contains_sub out_single_norm "{\"msg\""));
  Printf.printf "[PASS] test_ravel_test_fstar_diag_rendering\n%!"

let test_cc_stdlib () =
  assert (Cc.obj_path ~obj_dir:"dist/obj" "src/Kraken/Layout.c" = "dist/obj/src_Kraken_Layout.o");
  assert (Cc.obj_path ~obj_dir:"dist/obj" "./a/b.c" = "dist/obj/a_b.o");

  let dir = Filename.temp_dir "ravel_p4_cc_" "" in
  let inc_dir = Filename.concat dir "include" in
  let src_dir = Filename.concat dir "src" in
  let obj_dir = Filename.concat dir "obj" in
  Fs.mkdir_p inc_dir;
  Fs.mkdir_p src_dir;

  let hdr = Filename.concat inc_dir "common.h" in
  let src_a = Filename.concat src_dir "a.c" in
  let src_b = Filename.concat src_dir "b.c" in
  let extra = Filename.concat dir "gen.stamp" in
  write_file hdr "#define V 1\n";
  write_file src_a "int a(void) { return V; }\n";
  write_file src_b "int b(void) { return V; }\n";
  write_file extra "g1";

  let fake_cc = Filename.concat dir "fake_cc.sh" in
  write_file fake_cc (Printf.sprintf {|#!/bin/sh
is_mm=0
is_compile=0
is_strip=0
out=""
src=""
prev=""
for arg in "$@"; do
  if [ "$prev" = "-o" ]; then
    out="$arg"
    prev=""
    continue
  fi
  case "$arg" in
    -MM) is_mm=1 ;;
    -c) is_compile=1 ;;
    -s|-Wl,-S) is_strip=1 ;;
    -o) prev="-o" ;;
    *.c) src="$arg" ;;
  esac
done
if [ "$is_mm" = 1 ]; then
  echo "out.o: $src %s"
  exit 0
fi
mkdir -p "$(dirname "$out")"
if [ "$is_compile" = 1 ]; then
  echo "obj:$(cat "$src"):$(cat '%s')" > "$out"
else
  echo "linked:strip=$is_strip" > "$out"
fi
|} hdr hdr);
  Unix.chmod fake_cc 0o755;

  let env = Env.inherit_vars ["PATH"; "TMPDIR"] in
  let state_dir = Filename.concat dir ".ravel" in
  let config = Sched.default_config ~state_dir () in
  let out_exe1 = Filename.concat dir "dist/exe1" in
  let out_exe2 = Filename.concat dir "dist/exe2" in
  let out_dbg = Filename.concat dir "dist/exe_dbg" in

  let mk_reg () =
    let reg = Sched.create_registry () in
    Cc.register_tree ~rule_prefix:"cc:" ~env ~cc:fake_cc
      ~cflags:["-I" ^ inc_dir] ~tag:"cc-tree" ~obj_dir reg [src_a; src_b];
    Sched.add_rule reg "exe1" (fun () ->
      let objs = Effects.par_map (fun s -> Effects.need ("cc:" ^ s)) [src_a; src_b] in
      Cc.link ~tag:"cc-link" ~env ~cc:fake_cc ~ldflags:["-Wl,--gc-sections"] ~strip:true ~out:out_exe1 objs);
    Sched.add_rule reg "exe2" (fun () ->
      let objs = [Effects.need ("cc:" ^ src_a)] in
      Cc.link ~env ~cc:fake_cc ~out:out_exe2 objs);
    Sched.add_rule reg "exe_dbg" (fun () ->
      let objs = [Effects.need ("cc:" ^ src_a)] in
      Cc.link ~env ~cc:fake_cc ~ldflags:["-g"] ~strip:true ~out:out_dbg objs);
    Sched.add_phony reg "both" ["exe1"; "exe2"];
    reg
  in

  (* 1. Cold build of both executables shares a.o via DAG deduplication (4 execs: a.o, b.o, exe1, exe2) *)
  let r1 = Sched.run ~config ~shared_dir:None (mk_reg ()) "both" in
  assert (r1.execs_run = 4);
  assert (read_file out_exe1 = "linked:strip=1\n");
  assert (read_file out_exe2 = "linked:strip=0\n");

  (* 2. Warm rebuild -> 0 execs *)
  let r2 = Sched.run ~config ~shared_dir:None (mk_reg ()) "both" in
  assert (r2.execs_run = 0);

  (* 3. Header edit invalidates both .o files and relinks *)
  write_file hdr "#define V 2\n";
  let r3 = Sched.run ~config ~shared_dir:None (mk_reg ()) "both" in
  assert (r3.execs_run = 4);

  (* 4. -g overrides ~strip:true *)
  ignore (Sched.run ~config ~shared_dir:None (mk_reg ()) "exe_dbg");
  assert (read_file out_dbg = "linked:strip=0\n");

  (* 5. Cc.compile_many with ?tag and ?deps *)
  let many_obj_dir = Filename.concat dir "many_obj" in
  let out_many = Filename.concat dir "dist/many" in
  let mk_many_reg () =
    let reg = Sched.create_registry () in
    Sched.add_rule reg "many" (fun () ->
      let dep_art = Effects.input_file extra in
      let objs =
        Cc.compile_many ~env ~cc:fake_cc ~cflags:["-I" ^ inc_dir]
          ~tag:"cc-many" ~deps:[dep_art] ~obj_dir:many_obj_dir [src_a; src_b]
      in
      Cc.link ~tag:"cc-many-link" ~env ~cc:fake_cc ~inputs:[dep_art] ~out:out_many objs);
    reg
  in
  let specs = Handlers.dry_run (mk_many_reg ()) "many" in
  assert (List.exists (fun (sp : Effects.exec_spec) -> sp.tag = "cc-many") specs);
  let rm1 = Sched.run ~config ~shared_dir:None (mk_many_reg ()) "many" in
  assert (rm1.execs_run = 3);
  let rm2 = Sched.run ~config ~shared_dir:None (mk_many_reg ()) "many" in
  assert (rm2.execs_run = 0);
  Printf.printf "[PASS] test_cc_stdlib\n%!"

let test_multifile_ravel_manifest () =
  let dir = Filename.temp_dir "ravel_p4_multifile_" "" in
  let ravel_dir = Filename.concat dir "ravel" in
  Fs.mkdir_p ravel_dir;
  (* Alphabetical order (a_top < z_base) would fail without ocamldep topo-sort *)
  let z_mli = Filename.concat ravel_dir "z_base.mli" in
  let z_ml = Filename.concat ravel_dir "z_base.ml" in
  let a_ml = Filename.concat ravel_dir "a_top.ml" in
  let ravel_ml = Filename.concat dir "Ravel.ml" in

  write_file z_mli "val msg : string\n";
  write_file z_ml "let msg = \"multi-v1\"\n";
  write_file a_ml (String.concat "\n" [
    "open Ravel_kernel";
    "let add_rules reg =";
    "  Sched.add_rule reg \"all\" (fun () ->";
    "    Effects.exec1 ~tag:\"gen\" ~out:\"dist/out.txt\" \"sh\"";
    "      [\"-c\"; Printf.sprintf \"printf '%%s' %s > dist/out.txt\" Z_base.msg])";
    ""
  ]);
  write_file ravel_ml (String.concat "\n" [
    "open Ravel_kernel";
    "let () =";
    "  let reg = Sched.create_registry () in";
    "  A_top.add_rules reg;";
    "  Driver.main reg ~default_target:\"all\"";
    ""
  ]);

  let ravel_bin = Filename.concat (Sys.getcwd ()) "../bin/main.exe" in
  let run_build () =
    let cmd =
      Printf.sprintf "cd %s && %s --fast --no-shared-cas build >/dev/null"
        (Filename.quote dir) (Filename.quote ravel_bin)
    in
    assert (Sys.command cmd = 0)
  in

  run_build ();
  assert (read_file (Filename.concat dir "dist/out.txt") = "multi-v1");
  List.iter (fun ext ->
    assert (not (Sys.file_exists (Filename.concat ravel_dir ("z_base" ^ ext))));
    assert (not (Sys.file_exists (Filename.concat ravel_dir ("a_top" ^ ext))))
  ) [".cmi"; ".cmx"; ".cmo"; ".o"];

  (* Editing ravel/z_base.ml must invalidate driver.exe and rebuild *)
  write_file z_ml "let msg = \"multi-v2\"\n";
  run_build ();
  assert (read_file (Filename.concat dir "dist/out.txt") = "multi-v2");
  Printf.printf "[PASS] test_multifile_ravel_manifest\n%!"

let test_grouped_test_failures () =
  let dir = Filename.temp_dir "ravel_p4_grp_fail_" "" in
  let fake_sh = Filename.concat dir "fail_cmd.sh" in
  let ravel_ml = Filename.concat dir "Ravel.ml" in
  write_file fake_sh {|#!/bin/sh
echo "shared failure root cause" >&2
exit 1
|};
  Unix.chmod fake_sh 0o755;

  let body = String.concat "\n" [
    "open Ravel_kernel";
    "let () =";
    "  let reg = Sched.create_registry () in";
    "  Sched.add_rule reg \"shared_failing_node\" (fun () ->";
    Printf.sprintf "    Effects.exec1 ~tag:\"failing\" ~out:\"dist/fail.ok\" %S []);" fake_sh;
    "  Sched.add_test reg \"test_alpha\" (fun () ->";
    "    Effects.need \"shared_failing_node\");";
    "  Sched.add_test reg \"test_beta\" (fun () ->";
    "    Effects.need \"shared_failing_node\");";
    "  Driver.main reg ~default_target:\"test_alpha\"";
  ] in
  write_file ravel_ml (body ^ "\n");

  let ravel_bin = Filename.concat (Sys.getcwd ()) "../bin/main.exe" in
  let log_path = Filename.concat dir "out.log" in
  let cmd =
    Printf.sprintf "cd %s && NO_COLOR=1 %s --fast --no-shared-cas test > %s 2>&1"
      (Filename.quote dir) (Filename.quote ravel_bin) (Filename.quote log_path)
  in
  let rc = Sys.command cmd in
  assert (rc <> 0);
  let out = read_file log_path in
  (* Both tests report as FAIL in the summary *)
  assert (Driver.contains_sub out "[FAIL] test_alpha");
  assert (Driver.contains_sub out "[FAIL] test_beta");
  (* But the error card is grouped together, not duplicated *)
  assert (Driver.contains_sub out "▸ test_alpha, test_beta:");
  assert (not (Driver.contains_sub out "▸ test_alpha:"));
  assert (not (Driver.contains_sub out "▸ test_beta:"));
  Printf.printf "[PASS] test_grouped_test_failures\n%!"

let test_manifest_edit_preserves_other_rules_cache () =
  let dir = Filename.temp_dir "ravel_p4_epoch_gc_" "" in
  let ravel_dir = Filename.concat dir "ravel" in
  Unix.mkdir ravel_dir 0o755;
  let helper_ml = Filename.concat ravel_dir "helper.ml" in
  let ravel_ml = Filename.concat dir "Ravel.ml" in
  write_file (Filename.concat dir "in_a.txt") "aaa";
  write_file (Filename.concat dir "in_b.txt") "bbb";
  write_file helper_ml "let tag_a = \"v1\"\n";
  let body = String.concat "\n" [
    "open Ravel_kernel";
    "open Ravel_std";
    "let () =";
    "  let reg = Sched.create_registry () in";
    "  let env = Env.inherit_vars [\"PATH\"] in";
    "  Sched.add_rule reg \"a\" (fun () ->";
    "    List.hd (Effects.exec ~tag:\"a\" ~env ~inputs:[Artifact.of_file \"in_a.txt\"]";
    "      ~outputs:[\"out_a.txt\"] \"sh\" [\"-c\"; Printf.sprintf \"echo 1 >> runs_a.txt; printf %s > out_a.txt\" Helper.tag_a]));";
    "  Sched.add_rule reg \"b\" (fun () ->";
    "    List.hd (Effects.exec ~tag:\"b\" ~env ~inputs:[Artifact.of_file \"in_b.txt\"]";
    "      ~outputs:[\"out_b.txt\"] \"sh\" [\"-c\"; \"echo 1 >> runs_b.txt; cp in_b.txt out_b.txt\"]));";
    "  Driver.main reg ~default_target:\"a\"";
  ] in
  write_file ravel_ml (body ^ "\n");
  let ravel_bin = Filename.concat (Sys.getcwd ()) "../bin/main.exe" in
  let run_ok args =
    let cmd =
      Printf.sprintf "cd %s && NO_COLOR=1 %s --fast --no-shared-cas %s >/dev/null 2>&1"
        (Filename.quote dir) (Filename.quote ravel_bin) args
    in
    assert (Sys.command cmd = 0)
  in
  run_ok "build a b";
  assert (read_file (Filename.concat dir "out_a.txt") = "v1");
  assert (read_file (Filename.concat dir "out_b.txt") = "bbb");
  assert (String.trim (read_file (Filename.concat dir "runs_b.txt")) = "1");
  (* Edit ravel/helper.ml and rebuild ONLY target a (which triggers gc ~prune:true) *)
  write_file helper_ml "let tag_a = \"v2\"\n";
  run_ok "build a";
  assert (read_file (Filename.concat dir "out_a.txt") = "v2");
  (* Target b must NOT have been pruned from trace/CAS: rebuilding b must be 0 execs *)
  Unix.unlink (Filename.concat dir "out_b.txt");
  run_ok "build b";
  assert (read_file (Filename.concat dir "out_b.txt") = "bbb");
  assert (String.trim (read_file (Filename.concat dir "runs_b.txt")) = "1");
  Printf.printf "[PASS] test_manifest_edit_preserves_other_rules_cache\n%!"

let test_fstar_locate_lib_and_file () =
  let dir = Filename.temp_dir "ravel_p4_loc_" "" in
  let bin_dir = Filename.concat dir "bin" in
  let inc_dir = Filename.concat dir "inc" in
  let calls_file = Filename.concat dir "loc.calls" in
  let out_file = Filename.concat dir "loc.out" in
  Fs.mkdir_p bin_dir;
  Fs.mkdir_p inc_dir;
  write_file calls_file "";
  let fake_fstar = Filename.concat bin_dir "fstar.exe" in
  write_file fake_fstar (Printf.sprintf {|#!/bin/sh
echo x >> %s
while [ $# -gt 0 ]; do
  case "$1" in
    --locate_lib) echo "/opt/fake/lib/fstar"; exit 0 ;;
    --locate_file)
      target="$2"
      if [ -f %s/"$target" ]; then
        echo %s/"$target"
        exit 0
      fi
      exit 1 ;;
    *) shift ;;
  esac
done
exit 1
|} (Filename.quote calls_file) (Filename.quote inc_dir) (Filename.quote inc_dir));
  Unix.chmod fake_fstar 0o755;

  let env = Env.inherit_vars ["PATH"; "TMPDIR"] |> Env.prepend_path "PATH" bin_dir in
  let state_dir = Filename.concat dir ".ravel" in
  let config = Sched.default_config ~state_dir () in
  let mk_reg () =
    let reg = Sched.create_registry () in
    Sched.add_rule reg "loc" (fun () ->
      let lib = Fstar.locate_lib ~env () in
      let found = Option.value (Fstar.locate_file ~env ~includes:[inc_dir] "Foo.fsti") ~default:"NONE" in
      Effects.exec1 ~tag:"loc" ~stdout_to:out_file ~out:out_file "printf" ["%s|%s" ; lib ; found]);
    reg
  in

  let r1 = Sched.run ~config ~shared_dir:None (mk_reg ()) "loc" in
  assert (r1.execs_run = 1);
  assert (read_file out_file = "/opt/fake/lib/fstar|NONE");
  let c1 = String.length (read_file calls_file) in
  assert (c1 = 4);

  let r2 = Sched.run ~config ~shared_dir:None (mk_reg ()) "loc" in
  assert (r2.execs_run = 0);
  assert (String.length (read_file calls_file) = c1);

  write_file (Filename.concat inc_dir "Foo.fsti") "module Foo\n";
  let r3 = Sched.run ~config ~shared_dir:None (mk_reg ()) "loc" in
  assert (r3.execs_run = 1);
  assert (read_file out_file = "/opt/fake/lib/fstar|" ^ Filename.concat inc_dir "Foo.fsti");
  Printf.printf "[PASS] test_fstar_locate_lib_and_file\n%!"

let () =
  test_cargo_stdlib ();
  test_fstar_krml_helpers ();
  test_fs_stdlib ();
  test_cadical_stdlib ();
  test_std_ergonomic_helpers ();
  test_trust_report ();
  test_fstar_query_stats_profiling ();
  test_fstar_timing_and_stats_parsers ();
  test_quake_stability_sweep ();
  test_dep_parsers ();
  test_env_helpers ();
  test_cli_end_to_end ();
  test_standalone_embedded_sdk ();
  test_cli_help_docs_init_clean ();
  test_exec_filter_out ();
  test_fstar_tree_and_runtime ();
  test_ravel_test_runner ();
  test_ocamldep_and_parallel_tests ();
  test_stripped_link_flags ();
  test_failing_smt2_capture ();
  test_extract_ocaml_entries_and_outputs ();
  test_ravel_test_fstar_diag_rendering ();
  test_cc_stdlib ();
  test_multifile_ravel_manifest ();
  test_grouped_test_failures ();
  test_manifest_edit_preserves_other_rules_cache ();
  test_fstar_locate_lib_and_file ()
