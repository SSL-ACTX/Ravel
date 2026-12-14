open Ravel_kernel

let ravel_version = "0.1.0"
let ravel_abi_tag = "RAVEL_ABI_V1"

let kernel_modules =
  ["digest"; "proc"; "artifact"; "effects"; "cas"; "trace"; "mem"; "sched"; "handlers"; "driver"]

let std_modules =
  ["fs"; "env"; "cc"; "ocaml"; "fstar"; "rocq"; "cadical"; "cargo"]

let c_sources =
  ["blake3.c"; "blake3_dispatch.c"; "blake3_portable.c"; "blake3_stub.c"; "proc_stub.c"]

let print_main_help () =
  print_endline
{|ravel — pure, content-addressed, effect-driven build orchestrator

USAGE:
  ravel <command> [options] [args...]

PROJECT COMMANDS (requires Ravel.ml or build.ml):
  build [target]     Build target incrementally (default if omitted)
  test [filter]      Run project tests or filtered tests matching name/tag
  watch [target]     Watch audited inputs + Ravel.ml and rebuild on change
  dry-run [target]   Show planned exec commands without running them
  why [target]       Explain why target would rebuild
  audit [target]     Print reachable rules, executables, files, and env keys
  trust [target]     Audit TCB boundaries, admits, axioms, and lax flags
  perf [target]      Analyze DAG critical path & diff against baseline
  profile <module>   Profile F* per-declaration timing & compiler phases
  quake <module>     Run parallel Z3 random-seed sweeps to detect flaky proofs
  replay [target]    Rebuild uncached from scratch and verify determinism
  baseline [cmd]     Save or clear performance baseline (save|clear)
  graph [target]     Emit Graphviz DOT graph to stdout
  stats              Show trace duration/RSS telemetry and CAS usage
  gc [--prune]       Inspect or remove unreferenced CAS blobs
  trace [filter]     Verify CAS/trace integrity and inspect last flight log

STANDALONE COMMANDS (works anywhere):
  init [options]     Create a starter Ravel.ml in the current directory
  docs [topic]       Print or generate Markdown documentation
  clean [--all]      Remove compiled driver (.ravel/driver) or full .ravel/
  cache [cmd]        Inspect or clean cross-project shared CAS (status|clean)
  doctor             Check toolchains, F*/Z3 paths, Termux shims, and CAS health
  help [command]     Show help for ravel or a specific command
  version            Show ravel version

GLOBAL OPTIONS:
  --manifest FILE    Path to Ravel.ml / build.ml
  --state-dir DIR    State/CAS directory (default: .ravel)
  --fast             Use ocamlc bytecode for faster driver compilation
  --no-shared-cas    Disable cross-project shared CAS for this run
  -j, --jobs N       Max concurrent jobs
  -v, --verbose      Show cached exec hits
  --trace            Stream live cache hit/miss, cutoff, and materialization trace
  -q, --quiet        Suppress progress output
  -h, --help         Show this help and exit
  -V, --version      Show version and exit

Run 'ravel docs' for architecture, guide, API reference, and examples.|}

let print_cmd_help = function
  | "build" ->
    print_endline "Usage: ravel build [options] [target]\nBuilds target incrementally via .ravel/ CAS and Trace store."
  | "test" ->
    print_endline "Usage: ravel test [filter] [--list] [-f|--force] [options]\nRuns project test suite or filtered tests matching name or tag."
  | "watch" ->
    print_endline "Usage: ravel watch [options] [target]\nWatches audited inputs and Ravel.ml, rebuilding automatically on edits."
  | "dry-run" ->
    print_endline "Usage: ravel dry-run [options] [target]\nEvaluates rules and prints planned Exec commands without spawning subprocesses."
  | "why" ->
    print_endline "Usage: ravel why [options] [target]\nCompares current files/deps against .ravel/trace and prints the rebuild chain."
  | "audit" ->
    print_endline "Usage: ravel audit [options] [target]\nReports reachable rules, executables, source/input files, oracles, and env keys."
  | "trust" ->
    print_endline "Usage: ravel trust [--strict] [--deep] [options] [target]\nScans verified proofs for admits/axioms/lax flags and lists unverified TCB sources."
  | "perf" ->
    print_endline "Usage: ravel perf [--queries [filter]] [--limit N] [--fail-on-regression PCT] [target]\nComputes exact DAG critical path and diffs step times against .ravel/baseline.snap."
  | "quake" ->
    print_endline "Usage: ravel quake <module> [target] [--runs N] [-j N]\nRuns parallel F* verification sweeps across distinct Z3 random seeds (--z3refresh)." 
  | "profile" ->
    print_endline "Usage: ravel profile <module> [target] [--limit N] [-v]\nProfiles F* per-declaration elaboration/TC time and compiler phase stats (--timing --stats true)."
  | "baseline" ->
    print_endline "Usage: ravel baseline [save|clear]\nSaves or clears .ravel/baseline.snap for proof regression tracking."
  | "replay" ->
    print_endline "Usage: ravel replay [options] [target]\nRebuilds target uncached in an isolated trace and verifies bit-for-bit identical BLAKE3 hashes."
  | "graph" ->
    print_endline "Usage: ravel graph [options] [target]\nEmits Graphviz DOT representation of the reachable build DAG."
  | "stats" ->
    print_endline "Usage: ravel stats [--state-dir DIR]\nDisplays cached rule/exec count, CAS size, and slowest steps."
  | "trace" | "debug" ->
    print_endline "Usage: ravel trace [filter] [--state-dir DIR]\nVerifies CAS/trace integrity and prints the last build's flight log."
  | "gc" ->
    print_endline "Usage: ravel gc [--prune] [--state-dir DIR]\nCounts or deletes unreferenced CAS blobs and prunes stale exec records."
  | "init" ->
    print_endline "Usage: ravel init [--template bare|c|ocaml|fstar|rocq] [--force]\nCreates a starter Ravel.ml in the current directory."
  | "clean" ->
    print_endline "Usage: ravel clean [--all] [--state-dir DIR]\nRemoves .ravel/driver (or entire .ravel/ cache with --all)."
  | "cache" ->
    print_endline "Usage: ravel cache [status|clean]\nInspects or clears the cross-project shared CAS (~/.cache/ravel/shared)."
  | "doctor" ->
    print_endline "Usage: ravel doctor\nDiagnoses toolchain binaries, F* cache version, Z3 location, memory budget, and Shared CAS."
  | "docs" -> Docs.print_usage ()
  | _ -> print_main_help ()

let template_bare = {|open Ravel_kernel
open Ravel_std

let () =
  let reg = Sched.create_registry () in
  let env = Env.inherit_vars ["PATH"] in

  Sched.add_rule reg "all" (fun () ->
    let msg =
      if Sys.file_exists "README.md" then
        Printf.sprintf "bytes=%d" (String.length (Effects.read_file "README.md"))
      else "hello-ravel"
    in
    List.hd (Effects.exec
      ~tag:"hello"
      ~env
      ~outputs:["dist/stamp.txt"]
      "sh" ["-c"; Printf.sprintf "printf '%s\\n' > dist/stamp.txt" msg])
  );

  Driver.main reg ~default_target:"all"
|}

let template_c = {|open Ravel_kernel
open Ravel_std

let () =
  let reg = Sched.create_registry () in
  let env = Env.inherit_vars ["PATH"; "TMPDIR"] in
  let cflags = ["-O2"; "-Wall"] in
  let srcs = ["src/main.c"] in

  Sched.add_matcher reg (fun key ->
    if String.starts_with ~prefix:"obj:" key then
      let src = String.sub key 4 (String.length key - 4) in
      let out = "dist/" ^ Filename.chop_extension (Filename.basename src) ^ ".o" in
      Some (fun () -> Cc.compile ~env ~cflags ~out src)
    else None);

  Sched.add_rule reg "all" (fun () ->
    let objs = Effects.par_map (fun s -> Effects.need ("obj:" ^ s)) srcs in
    Cc.link ~env ~out:"dist/app" objs);

  Driver.main reg ~default_target:"all"
|}

let template_ocaml = {|open Ravel_kernel
open Ravel_std

let () =
  let reg = Sched.create_registry () in
  let env = Env.current () in

  Sched.add_rule reg "all" (fun () ->
    let obj = Ocaml.compile_opt ~env ~out:"dist/main.cmx" "src/main.ml" in
    Ocaml.link_opt ~env ~out:"dist/app" [obj]);

  Driver.main reg ~default_target:"all"
|}

let template_fstar = {|open Ravel_kernel
open Ravel_std

let () =
  let reg = Sched.create_registry () in
  let base_env =
    Env.current ()
    |> Env.when_os `Android (Env.set "LD_PRELOAD" "/system/lib64/libm.so")
  in
  let includes = ["src"] in

  Sched.add_rule reg "verify" (fun () ->
    let env = Env.capture_shell base_env "fstar.exe --ocamlenv" in
    Fstar.check ~env ~includes ~cache_dir:".cache"
      ~out:".cache/Main.fst.checked" "src/Main.fst");

  Driver.main reg ~default_target:"verify"
|}

let template_rocq = {|open Ravel_kernel
open Ravel_std

let () =
  let reg = Sched.create_registry () in
  let env = Env.inherit_vars ["PATH"; "ROCQLIB"] in

  Sched.add_rule reg "all" (fun () ->
    Rocq.compile ~env ~out:"theories/Main.vo" "theories/Main.v");

  Driver.main reg ~default_target:"all"
|}

let cmd_init args =
  let tpl = ref "bare" in
  let force = ref false in
  let rec parse = function
    | [] -> ()
    | ("-h" | "--help") :: _ -> print_cmd_help "init"; exit 0
    | "--template" :: t :: rest -> tpl := t; parse rest
    | "--force" :: rest -> force := true; parse rest
    | x :: _ ->
      prerr_endline ("ravel init: unknown argument: " ^ x);
      exit 2
  in
  parse args;
  if Sys.file_exists "Ravel.ml" && not !force then begin
    prerr_endline "ravel init: Ravel.ml already exists (pass --force to overwrite)";
    exit 1
  end;
  let body =
    match !tpl with
    | "bare" -> template_bare
    | "c" -> template_c
    | "ocaml" -> template_ocaml
    | "fstar" -> template_fstar
    | "rocq" -> template_rocq
    | other ->
      prerr_endline ("ravel init: unknown template '" ^ other ^ "' (bare|c|ocaml|fstar|rocq)");
      exit 2
  in
  Out_channel.with_open_bin "Ravel.ml" (fun oc -> output_string oc body);
  Printf.printf "Created Ravel.ml (template: %s)\n" !tpl

let rec rm_rf path =
  if Sys.file_exists path then begin
    let st = Unix.lstat path in
    match st.Unix.st_kind with
    | Unix.S_DIR ->
      Array.iter (fun name -> rm_rf (Filename.concat path name)) (Sys.readdir path);
      Unix.rmdir path
    | _ -> Unix.unlink path
  end

let run_capture_trimmed cmd =
  try
    let ic = Unix.open_process_in cmd in
    let buf = Buffer.create 128 in
    (try while true do Buffer.add_string buf (input_line ic ^ "\n") done with End_of_file -> ());
    let st = Unix.close_process_in ic in
    let out = String.trim (Buffer.contents buf) in
    match st with Unix.WEXITED 0 -> Some out | _ -> None
  with _ -> None

let cmd_doctor () =
  let ok_mark = "\x1b[1;32m[OK  ]\x1b[0m" in
  let warn_mark = "\x1b[1;33m[WARN]\x1b[0m" in
  let miss_mark = "\x1b[2m[MISS]\x1b[0m" in
  let is_tty = Unix.isatty Unix.stdout in
  let tag s =
    if is_tty then s
    else match s with
    | x when x = ok_mark -> "[OK  ]"
    | x when x = warn_mark -> "[WARN]"
    | _ -> "[MISS]"
  in
  let check_bin name required =
    match run_capture_trimmed ("command -v " ^ Filename.quote name ^ " 2>/dev/null") with
    | Some p -> Printf.printf "  %s %-12s %s\n" (tag ok_mark) name p; Some p
    | None ->
      let m = if required then warn_mark else miss_mark in
      Printf.printf "  %s %-12s not found in PATH\n" (tag m) name;
      None
  in
  Printf.printf "Ravel environment check:\n";
  Printf.printf "  %s %-12s %s\n" (tag ok_mark) "ravel" Sys.executable_name;
  ignore (check_bin "ocamlopt" true);
  ignore (check_bin "ocamlc" false);
  ignore (check_bin "ocamlfind" false);
  ignore (check_bin "fstar.exe" false);
  ignore (check_bin "z3" false);
  ignore (check_bin "krml" false);
  ignore (check_bin "clang" false);
  ignore (check_bin "cargo" false);
  ignore (check_bin "cadical" false);
  Ravel_std.Fstar.doctor_check ~ok_tag:(tag ok_mark) ~warn_tag:(tag warn_mark) ~run_capture:run_capture_trimmed ();
  Ravel_std.Cadical.doctor_check ~ok_tag:(tag ok_mark) ~warn_tag:(tag warn_mark) ~run_capture:run_capture_trimmed ();

  Printf.printf "\nHost & storage:\n";
  let mem = Mem.default_config () in
  let avail_kb = mem.avail_kb_fn () in
  Printf.printf "  %s %-16s %d MiB free (%d CPUs max, %d MiB reserve)\n"
    (tag ok_mark) "thermostat" (avail_kb / 1024) mem.max_cpus (mem.reserve_kb / 1024);
  let tmpdir = Option.value (Sys.getenv_opt "TMPDIR") ~default:"/tmp" in
  let tmp_ok = Sys.file_exists tmpdir && Sys.is_directory tmpdir in
  Printf.printf "  %s %-16s %s\n"
    (tag (if tmp_ok then ok_mark else warn_mark)) "TMPDIR" tmpdir;
  if Sys.file_exists "/system/lib64/libm.so" || Sys.file_exists "/system/lib/libm.so" then begin
    let libm = if Sys.file_exists "/system/lib64/libm.so" then "/system/lib64/libm.so" else "/system/lib/libm.so" in
    Printf.printf "  %s %-16s %s\n" (tag ok_mark) "android libm" libm
  end;
  (match Trace.shared_dir () with
  | None -> Printf.printf "  %s %-16s disabled\n" (tag warn_mark) "shared_cas"
  | Some sdir ->
    let execs, blobs, bytes = Trace.shared_stats sdir in
    Printf.printf "  %s %-16s %s (%d execs, %d blobs, %.2f MiB)\n"
      (tag ok_mark) "shared_cas" sdir execs blobs (float_of_int bytes /. (1024.0 *. 1024.0)))

let cmd_cache args =
  match Trace.shared_dir () with
  | None ->
    print_endline "Shared CAS is disabled (RAVEL_SHARED_CAS=off)."
  | Some dir ->
    (match args with
    | [] | ["status"] ->
      let execs, blobs, bytes = Trace.shared_stats dir in
      Printf.printf "Shared CAS dir : %s\n" dir;
      Printf.printf "Cached execs   : %d\n" execs;
      Printf.printf "CAS blobs      : %d (%.2f MiB)\n"
        blobs (float_of_int bytes /. (1024.0 *. 1024.0))
    | ["clean"] ->
      let rm_execs, rm_blobs = Trace.shared_clean dir in
      Printf.printf "Cleared shared CAS (%s): removed %d execs, %d blobs.\n"
        dir rm_execs rm_blobs
    | ("-h" | "--help") :: _ ->
      print_cmd_help "cache"
    | other :: _ ->
      prerr_endline ("ravel cache: unknown subcommand: " ^ other ^ " (expected status|clean)");
      exit 2)

let cmd_clean ~state_dir args =
  let all = ref false in
  let rec parse = function
    | [] -> ()
    | ("-h" | "--help") :: _ -> print_cmd_help "clean"; exit 0
    | "--all" :: rest -> all := true; parse rest
    | x :: _ ->
      prerr_endline ("ravel clean: unknown argument: " ^ x);
      exit 2
  in
  parse args;
  let target = if !all then state_dir else Filename.concat state_dir "driver" in
  if Sys.file_exists target then begin
    rm_rf target;
    Printf.printf "Removed %s\n" target
  end else
    Printf.printf "Nothing to clean (%s not found)\n" target

let rec find_manifest_upwards dir =
  let cand1 = Filename.concat dir "Ravel.ml" in
  if Sys.file_exists cand1 then Some cand1
  else
    let cand2 = Filename.concat dir "build.ml" in
    if Sys.file_exists cand2 then Some cand2
    else
      let parent = Filename.dirname dir in
      if parent = dir then None else find_manifest_upwards parent

let read_cmd_stdout cmd =
  let ic = Unix.open_process_in cmd in
  let out = In_channel.input_all ic in
  match Unix.close_process_in ic with
  | Unix.WEXITED 0 -> Some (String.trim out)
  | _ -> None

let which prog =
  if String.contains prog '/' then
    if Sys.file_exists prog && not (Sys.is_directory prog) then Some prog else None
  else
    match Sys.getenv_opt "PATH" with
    | None -> None
    | Some path ->
      String.split_on_char ':' path
      |> List.find_map (fun dir ->
        let full = Filename.concat dir prog in
        if Sys.file_exists full && not (Sys.is_directory full) then Some full else None)

let ensure_dir dir =
  let rec mkdir_p d =
    if d = "" || d = "." || d = "/" then ()
    else if Sys.file_exists d then ()
    else begin
      mkdir_p (Filename.dirname d);
      try Unix.mkdir d 0o755 with Unix.Unix_error (Unix.EEXIST, _, _) -> ()
    end
  in
  mkdir_p dir

let run_checked cmd =
  let rc = Sys.command cmd in
  if rc <> 0 then failwith (Printf.sprintf "Command failed (exit %d): %s" rc cmd)

type ocaml_cfg = {
  version : string;
  arch : string;
  system : string;
  stdlib : string;
  cc : string;
}

let probe_ocaml_config compiler =
  match read_cmd_stdout (Filename.quote compiler ^ " -config") with
  | None -> failwith ("Cannot query configuration from " ^ compiler)
  | Some raw ->
    let tbl = Hashtbl.create 32 in
    String.split_on_char '\n' raw
    |> List.iter (fun line ->
      match String.index_opt line ':' with
      | None -> ()
      | Some i ->
        let k = String.trim (String.sub line 0 i) in
        let v = String.trim (String.sub line (i + 1) (String.length line - i - 1)) in
        Hashtbl.replace tbl k v);
    let get k d = Option.value (Hashtbl.find_opt tbl k) ~default:d in
    {
      version = get "version" "unknown";
      arch = get "architecture" "unknown";
      system = get "system" "unknown";
      stdlib = get "standard_library" "";
      cc = Option.value (Sys.getenv_opt "RAVEL_CC") ~default:(get "c_compiler" "cc");
    }

let user_cache_dir () =
  match Sys.getenv_opt "XDG_CACHE_HOME" with
  | Some d when d <> "" -> Filename.concat d "ravel"
  | _ ->
    match Sys.getenv_opt "HOME" with
    | Some h when h <> "" -> Filename.concat h ".cache/ravel"
    | _ -> Filename.concat (Filename.get_temp_dir_name ()) "ravel-cache"

let sdk_digest () =
  let b = Digest.Builder.create "SDK_V1" in
  List.iter (fun (name, body) ->
    Digest.Builder.add_str b name;
    Digest.Builder.add_str b body
  ) Embedded_sdk.files;
  String.sub (Digest.to_hex (Digest.Builder.finish b)) 0 16

let ensure_embedded_sdk ~compiler ~native (cfg : ocaml_cfg) =
  let mode_str = if native then "native" else "byte" in
  let sdk_id =
    Printf.sprintf "%s-%s-%s-%s-%s"
      mode_str cfg.version cfg.arch cfg.system (sdk_digest ())
  in
  let sdk_dir = Filename.concat (user_cache_dir ()) ("sdk/" ^ sdk_id) in
  let stamp = Filename.concat sdk_dir ".ready" in
  let lib_name k = if native then k ^ ".cmxa" else k ^ ".cma" in
  let stubs_a = Filename.concat sdk_dir "libravel_kernel_stubs.a" in
  if Sys.file_exists stamp
     && Sys.file_exists (Filename.concat sdk_dir (lib_name "ravel_kernel"))
     && Sys.file_exists (Filename.concat sdk_dir (lib_name "ravel_std"))
     && Sys.file_exists stubs_a
  then sdk_dir
  else begin
    let c_dir = Filename.concat sdk_dir "c" in
    let k_dir = Filename.concat sdk_dir "kernel" in
    let s_dir = Filename.concat sdk_dir "std" in
    ensure_dir c_dir; ensure_dir k_dir; ensure_dir s_dir;
    List.iter (fun (rel, content) ->
      let dst = Filename.concat sdk_dir rel in
      Out_channel.with_open_bin dst (fun oc -> output_string oc content)
    ) Embedded_sdk.files;

    let c_flags =
      "-O3 -fPIC -D_GNU_SOURCE -DBLAKE3_NO_SSE2 -DBLAKE3_NO_SSE41 "
      ^ "-DBLAKE3_NO_AVX2 -DBLAKE3_NO_AVX512 -DBLAKE3_USE_NEON=0"
    in
    let objs =
      List.map (fun src ->
        let src_p = Filename.concat c_dir src in
        let obj_p = Filename.concat c_dir (Filename.chop_extension src ^ ".o") in
        let cmd =
          Printf.sprintf "%s %s -I %s -I %s -c %s -o %s"
            cfg.cc c_flags (Filename.quote cfg.stdlib) (Filename.quote c_dir)
            (Filename.quote src_p) (Filename.quote obj_p)
        in
        run_checked cmd;
        obj_p
      ) c_sources
    in
    let ar = Option.value (Sys.getenv_opt "AR") ~default:"ar" in
    run_checked
      (String.concat " " (ar :: "rcs" :: Filename.quote stubs_a :: List.map Filename.quote objs));

    let comp = Filename.quote compiler in
    let k_objs =
      List.map (fun m ->
        let mli = Filename.concat k_dir (m ^ ".mli") in
        let ml = Filename.concat k_dir (m ^ ".ml") in
        let obj = Filename.concat k_dir (m ^ (if native then ".cmx" else ".cmo")) in
        run_checked (Printf.sprintf "%s -I %s -I +unix -c %s" comp (Filename.quote k_dir) (Filename.quote mli));
        run_checked (Printf.sprintf "%s -for-pack Ravel_kernel -I %s -I +unix -c %s" comp (Filename.quote k_dir) (Filename.quote ml));
        obj
      ) kernel_modules
    in
    let k_pack = Filename.concat sdk_dir (if native then "ravel_kernel.cmx" else "ravel_kernel.cmo") in
    let k_lib = Filename.concat sdk_dir (lib_name "ravel_kernel") in
    run_checked (Printf.sprintf "%s -pack -o %s %s" comp (Filename.quote k_pack) (String.concat " " (List.map Filename.quote k_objs)));
    run_checked (Printf.sprintf "%s -a -o %s %s" comp (Filename.quote k_lib) (Filename.quote k_pack));

    let s_objs =
      List.map (fun m ->
        let mli = Filename.concat s_dir (m ^ ".mli") in
        let ml = Filename.concat s_dir (m ^ ".ml") in
        let obj = Filename.concat s_dir (m ^ (if native then ".cmx" else ".cmo")) in
        run_checked (Printf.sprintf "%s -I %s -I %s -I +unix -c %s" comp (Filename.quote sdk_dir) (Filename.quote s_dir) (Filename.quote mli));
        run_checked (Printf.sprintf "%s -for-pack Ravel_std -I %s -I %s -I +unix -c %s" comp (Filename.quote sdk_dir) (Filename.quote s_dir) (Filename.quote ml));
        obj
      ) std_modules
    in
    let s_pack = Filename.concat sdk_dir (if native then "ravel_std.cmx" else "ravel_std.cmo") in
    let s_lib = Filename.concat sdk_dir (lib_name "ravel_std") in
    run_checked (Printf.sprintf "%s -pack -o %s %s" comp (Filename.quote s_pack) (String.concat " " (List.map Filename.quote s_objs)));
    run_checked (Printf.sprintf "%s -a -o %s %s" comp (Filename.quote s_lib) (Filename.quote s_pack));

    Out_channel.with_open_bin stamp (fun oc -> output_string oc "ok\n");
    sdk_dir
  end

let resolve_sdk ~compiler ~native (cfg : ocaml_cfg) =
  match Sys.getenv_opt "RAVEL_LIB_DIR" with
  | Some d when d <> "" ->
    (String.split_on_char ':' d, [])
  | _ ->
    let exe_dir = Filename.dirname Sys.executable_name in
    let dev_kernel = Filename.concat exe_dir "../lib/kernel" in
    let dev_std = Filename.concat exe_dir "../lib/std" in
    let install_kernel = Filename.concat exe_dir "../lib/ravel/kernel" in
    let install_std = Filename.concat exe_dir "../lib/ravel/std" in
    let version_matches = String.equal cfg.version Sys.ocaml_version in
    if version_matches &&
       (Sys.file_exists (Filename.concat dev_kernel "ravel_kernel.cmxa") ||
        Sys.file_exists (Filename.concat dev_kernel "ravel_kernel.cma"))
    then
      let inc =
        [
          dev_kernel;
          Filename.concat dev_kernel ".ravel_kernel.objs/native";
          Filename.concat dev_kernel ".ravel_kernel.objs/byte";
          dev_std;
          Filename.concat dev_std ".ravel_std.objs/native";
          Filename.concat dev_std ".ravel_std.objs/byte";
        ]
        |> List.filter Sys.file_exists
      in
      (inc, [])
    else if version_matches && Sys.file_exists install_kernel then
      ([install_kernel; install_std] |> List.filter Sys.file_exists, [])
    else
      let sdk_dir = ensure_embedded_sdk ~compiler ~native cfg in
      ([sdk_dir], [Filename.concat sdk_dir "libravel_kernel_stubs.a"])

let discover_manifest_helpers manifest_path =
  let root = Filename.dirname manifest_path in
  let helper_dir = Filename.concat root "ravel" in
  if Sys.file_exists helper_dir && Sys.is_directory helper_dir then
    Sys.readdir helper_dir
    |> Array.to_list
    |> List.filter (fun name ->
      Filename.check_suffix name ".ml" || Filename.check_suffix name ".mli")
    |> List.sort String.compare
    |> List.map (Filename.concat helper_dir)
    |> List.filter (fun p -> Sys.file_exists p && not (Sys.is_directory p))
  else []

let topo_sort_helper_modules ~compiler staged_paths =
  let mod_of p =
    String.capitalize_ascii (Filename.chop_extension (Filename.basename p))
  in
  let ml_tbl = Hashtbl.create 16 in
  let mli_tbl = Hashtbl.create 16 in
  List.iter (fun p ->
    let m = mod_of p in
    if Filename.check_suffix p ".mli" then Hashtbl.replace mli_tbl m p
    else Hashtbl.replace ml_tbl m p
  ) staged_paths;
  let all_mods =
    (Hashtbl.fold (fun m _ acc -> m :: acc) mli_tbl []
     @ Hashtbl.fold (fun m _ acc -> m :: acc) ml_tbl [])
    |> List.sort_uniq String.compare
  in
  let deps_tbl : (string, string list) Hashtbl.t = Hashtbl.create 16 in
  let ocamldep_bin =
    let dir = Filename.dirname compiler in
    let cand = Filename.concat dir "ocamldep" in
    if Sys.file_exists cand && not (Sys.is_directory cand) then Some cand
    else which "ocamldep"
  in
  (match ocamldep_bin with
  | Some dep_bin when staged_paths <> [] ->
    let cmd =
      String.concat " "
        (Filename.quote dep_bin :: "-modules" :: List.map Filename.quote staged_paths)
    in
    (match read_cmd_stdout cmd with
    | None -> ()
    | Some raw ->
      String.split_on_char '\n' raw
      |> List.iter (fun line ->
        match String.rindex_opt line ':' with
        | None -> ()
        | Some idx ->
          let file = String.trim (String.sub line 0 idx) in
          let m = mod_of file in
          let rhs = String.sub line (idx + 1) (String.length line - idx - 1) in
          let mods =
            String.split_on_char ' ' rhs
            |> List.map String.trim
            |> List.filter (fun dm ->
              dm <> "" && dm <> m && (Hashtbl.mem ml_tbl dm || Hashtbl.mem mli_tbl dm))
          in
          let prev = Option.value (Hashtbl.find_opt deps_tbl m) ~default:[] in
          Hashtbl.replace deps_tbl m (List.sort_uniq String.compare (prev @ mods))))
  | _ -> ());
  let state : (string, int) Hashtbl.t = Hashtbl.create 16 in
  let order = ref [] in
  let rec visit m =
    match Hashtbl.find_opt state m with
    | Some 2 -> ()
    | Some 1 -> ()
    | _ ->
      Hashtbl.replace state m 1;
      let deps = Option.value (Hashtbl.find_opt deps_tbl m) ~default:[] in
      List.iter visit deps;
      Hashtbl.replace state m 2;
      order := m :: !order
  in
  List.iter visit all_mods;
  List.rev !order
  |> List.map (fun m -> (Hashtbl.find_opt mli_tbl m, Hashtbl.find_opt ml_tbl m))

let compile_and_exec manifest_path forward_args ~fast ~state_dir_rel =
  let root = Filename.dirname manifest_path in
  let state_dir =
    if Filename.is_relative state_dir_rel then Filename.concat root state_dir_rel
    else state_dir_rel
  in
  let drv_dir = Filename.concat state_dir "driver" in
  ensure_dir drv_dir;
  let drv_exe = Filename.concat drv_dir "driver.exe" in
  let drv_hash_file = Filename.concat drv_dir "driver.hash" in

  let opt_bin =
    match Sys.getenv_opt "RAVEL_OCAMLOPT" with
    | Some p -> Some p
    | None -> which "ocamlopt"
  in
  let byte_bin =
    match Sys.getenv_opt "RAVEL_OCAMLC" with
    | Some p -> Some p
    | None -> which "ocamlc"
  in
  let native, compiler =
    if (not fast) && Option.is_some opt_bin then (true, Option.get opt_bin)
    else match byte_bin with
      | Some c -> (false, c)
      | None ->
        (match opt_bin with
        | Some o -> (true, o)
        | None -> failwith "No ocamlopt or ocamlc compiler found on PATH")
  in
  let b_manifest = Digest.Builder.create "MANIFEST_EPOCH_V1" in
  let helper_files = discover_manifest_helpers manifest_path in
  Digest.Builder.add_digest b_manifest (Digest.file manifest_path);
  Digest.Builder.add_int b_manifest (List.length helper_files);
  List.iter (fun p ->
    Digest.Builder.add_str b_manifest p;
    Digest.Builder.add_digest b_manifest (Digest.file p)
  ) helper_files;
  let manifest_epoch = Digest.to_hex (Digest.Builder.finish b_manifest) in

  let b_fast = Digest.Builder.create "DRV_FAST_V2" in
  Digest.Builder.add_str b_fast ravel_abi_tag;
  (if Sys.file_exists Sys.executable_name && not (Sys.is_directory Sys.executable_name) then
    Digest.Builder.add_digest b_fast (Digest.file Sys.executable_name));
  Digest.Builder.add_str b_fast (if native then "native" else "byte");
  Digest.Builder.add_str b_fast compiler;
  Digest.Builder.add_str b_fast manifest_epoch;
  let fast_hash = Digest.to_hex (Digest.Builder.finish b_fast) in

  let up_to_date =
    Sys.file_exists drv_exe && Sys.file_exists drv_hash_file &&
    String.trim (In_channel.with_open_bin drv_hash_file In_channel.input_all) = fast_hash
  in

  if not up_to_date then begin
    let cfg = probe_ocaml_config compiler in
    let inc_dirs, extra_archives = resolve_sdk ~compiler ~native cfg in
    let quiet = List.mem "-q" forward_args || List.mem "--quiet" forward_args in
    if not quiet then prerr_endline ("[ravel] compiling " ^ Filename.basename manifest_path ^ "...");
    let unix_lib, k_lib, s_lib, extra =
      if native then "unix.cmxa", "ravel_kernel.cmxa", "ravel_std.cmxa", ["-ccopt"; "-s"]
      else "unix.cma", "ravel_kernel.cma", "ravel_std.cma", ["-custom"]
    in
    let inc_flags = List.concat_map (fun d -> ["-I"; d]) inc_dirs in
    let common_inc = ["-I"; "+unix"; "-I"; drv_dir] @ inc_flags in
    let staged_helpers =
      List.map (fun src_p ->
        let dst_p = Filename.concat drv_dir (Filename.basename src_p) in
        let body = In_channel.with_open_bin src_p In_channel.input_all in
        Out_channel.with_open_bin dst_p (fun oc ->
          Printf.fprintf oc "# 1 %S\n%s" src_p body);
        dst_p
      ) helper_files
    in
    let ordered_mods = topo_sort_helper_modules ~compiler staged_helpers in
    let helper_objs =
      List.filter_map (fun (mli_opt, ml_opt) ->
        (match mli_opt with
        | None -> ()
        | Some mli_p ->
          let args = common_inc @ ["-c"; mli_p] in
          run_checked (String.concat " " (Filename.quote compiler :: List.map Filename.quote args)));
        match ml_opt with
        | None -> None
        | Some ml_p ->
          let args = common_inc @ ["-c"; ml_p] in
          run_checked (String.concat " " (Filename.quote compiler :: List.map Filename.quote args));
          let ext = if native then ".cmx" else ".cmo" in
          Some (Filename.chop_extension ml_p ^ ext)
      ) ordered_mods
    in
    let staged_ml = Filename.concat drv_dir "_ravel_manifest.ml" in
    let src_body = In_channel.with_open_bin manifest_path In_channel.input_all in
    Out_channel.with_open_bin staged_ml (fun oc ->
      Printf.fprintf oc "# 1 %S\n%s" manifest_path src_body);
    let args =
      extra @ common_inc
      @ [unix_lib; k_lib; s_lib]
      @ helper_objs
      @ [staged_ml]
      @ extra_archives
      @ ["-o"; drv_exe]
    in
    let cmd = String.concat " " (Filename.quote compiler :: List.map Filename.quote args) in
    let rc = Sys.command cmd in
    if rc <> 0 then begin
      prerr_endline ("ravel: failed to compile " ^ manifest_path);
      exit rc
    end;
    Out_channel.with_open_bin drv_hash_file (fun oc -> output_string oc (fast_hash ^ "\n"))
  end;
  Unix.putenv "RAVEL_DRIVER_EPOCH" manifest_epoch;

  Sys.chdir root;
  let argv = Array.of_list (drv_exe :: forward_args) in
  if List.mem "watch" forward_args then begin
    let watch_loop () =
      match Unix.fork () with
      | 0 -> Unix.execv drv_exe argv
      | pid ->
        let rec wait_child () =
          match Unix.waitpid [] pid with
          | _, Unix.WEXITED 75 ->
            (* Manifest changed: re-exec ravel itself to recompile build.ml *)
            Unix.execvp Sys.executable_name Sys.argv
          | _, Unix.WEXITED code -> exit code
          | _, Unix.WSIGNALED _ -> exit 130
          | _, Unix.WSTOPPED _ -> wait_child ()
          | exception Unix.Unix_error (Unix.EINTR, _, _) -> wait_child ()
        in
        wait_child ()
    in
    watch_loop ()
  end else
    Unix.execv drv_exe argv

let () =
  let raw_args = Array.to_list Sys.argv |> List.tl in
  let fast = ref false in
  let manifest_opt = ref None in
  let state_dir = ref ".ravel" in
  let prune = ref true in
  let rec extract_globals acc = function
    | [] -> List.rev acc
    | "--fast" :: rest -> fast := true; extract_globals acc rest
    | "--manifest" :: m :: rest -> manifest_opt := Some m; extract_globals acc rest
    | "--state-dir" :: d :: rest -> state_dir := d; extract_globals (d :: "--state-dir" :: acc) rest
    | "--prune" :: rest -> prune := true; extract_globals ("--prune" :: acc) rest
    | "--dry-run" :: rest -> prune := false; extract_globals ("--dry-run" :: acc) rest
    | "--no-shared-cas" :: rest -> Unix.putenv "RAVEL_SHARED_CAS" "off"; extract_globals acc rest
    | x :: rest -> extract_globals (x :: acc) rest
  in
  let args = extract_globals [] raw_args in
  let has_manifest () =
    match !manifest_opt with
    | Some m -> Sys.file_exists m
    | None -> Option.is_some (find_manifest_upwards (Sys.getcwd ()))
  in
  match args with
  | ("-V" | "--version" | "version") :: _ ->
    Printf.printf "ravel %s (ocaml %s)\n" ravel_version Sys.ocaml_version
  | ("-h" | "--help") :: _ when not (has_manifest ()) ->
    print_main_help ()
  | "help" :: sub :: _ when not (has_manifest ()) ->
    print_cmd_help sub
  | ["help"] when not (has_manifest ()) ->
    print_main_help ()
  | "docs" :: rest ->
    Docs.run rest
  | "cache" :: rest ->
    cmd_cache rest
  | "doctor" :: _ ->
    cmd_doctor ()
  | "init" :: rest ->
    cmd_init rest
  | "clean" :: rest ->
    let dir =
      match !manifest_opt with
      | Some m -> Filename.concat (Filename.dirname m) !state_dir
      | None ->
        (match find_manifest_upwards (Sys.getcwd ()) with
        | Some m -> Filename.concat (Filename.dirname m) !state_dir
        | None -> !state_dir)
    in
    cmd_clean ~state_dir:dir rest
  | "stats" :: _ ->
    let dir =
      match !manifest_opt with
      | Some m -> Filename.concat (Filename.dirname m) !state_dir
      | None ->
        (match find_manifest_upwards (Sys.getcwd ()) with
        | Some m -> Filename.concat (Filename.dirname m) !state_dir
        | None -> !state_dir)
    in
    Driver.print_stats ~state_dir:dir ()
  | "gc" :: _ ->
    let dir =
      match !manifest_opt with
      | Some m -> Filename.concat (Filename.dirname m) !state_dir
      | None ->
        (match find_manifest_upwards (Sys.getcwd ()) with
        | Some m -> Filename.concat (Filename.dirname m) !state_dir
        | None -> !state_dir)
    in
    Driver.print_gc ~state_dir:dir ~prune:!prune ()
  | _ ->
    (match args with
    | _ :: ("-h" | "--help") :: _ ->
      (match args with cmd :: _ -> print_cmd_help cmd | [] -> print_main_help ())
    | _ ->
      let manifest =
        match !manifest_opt with
        | Some m ->
          if not (Sys.file_exists m) then begin
            prerr_endline ("ravel: manifest not found: " ^ m);
            exit 2
          end;
          m
        | None ->
          (match find_manifest_upwards (Sys.getcwd ()) with
          | Some m -> m
          | None ->
            prerr_endline "ravel: no build.ml or Ravel.ml found here.";
            prerr_endline "Run 'ravel init' to create one, 'ravel docs' to read the manual, or 'ravel --help'.";
            exit 2)
      in
      compile_and_exec manifest args ~fast:!fast ~state_dir_rel:!state_dir)
