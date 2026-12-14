let use_color =
  let no_color =
    match Sys.getenv_opt "NO_COLOR" with
    | Some s when s <> "" -> true
    | _ -> false
  in
  let force_color =
    let is_truthy = function Some ("1" | "true" | "yes" | "always") -> true | _ -> false in
    is_truthy (Sys.getenv_opt "CLICOLOR_FORCE") || is_truthy (Sys.getenv_opt "FORCE_COLOR")
  in
  not no_color && (force_color || Unix.isatty Unix.stdout)

let col_bold s   = if use_color then "\x1b[1m" ^ s ^ "\x1b[0m" else s
let col_dim s    = if use_color then "\x1b[2m" ^ s ^ "\x1b[0m" else s
let col_green s  = if use_color then "\x1b[32m" ^ s ^ "\x1b[0m" else s
let col_red s    = if use_color then "\x1b[31m" ^ s ^ "\x1b[0m" else s
let col_yellow s = if use_color then "\x1b[33m" ^ s ^ "\x1b[0m" else s
let col_cyan s   = if use_color then "\x1b[36m" ^ s ^ "\x1b[0m" else s

let tag_run  = if use_color then "\x1b[1;36m[RUN ]\x1b[0m" else "[RUN ]"
let tag_ok   = if use_color then "\x1b[1;32m[OK  ]\x1b[0m" else "[OK  ]"
let tag_warn = if use_color then "\x1b[1;33m[WARN]\x1b[0m" else "[WARN]"
let tag_pass = if use_color then "\x1b[1;32m[PASS]\x1b[0m" else "[PASS]"
let tag_fail = if use_color then "\x1b[1;31m[FAIL]\x1b[0m" else "[FAIL]"
let tag_hit  = if use_color then "\x1b[2;32m[HIT ]\x1b[0m" else "[HIT ]"

let print_stats ?(state_dir = ".ravel") ?(limit = 10) () =
  let st = Handlers.stats ~state_dir ~limit () in
  Printf.printf "Rules cached : %d\n" st.rule_count;
  Printf.printf "Execs cached : %d\n" st.exec_count;
  Printf.printf "CAS objects  : %d (%.2f MiB)\n"
    st.cas_blobs (float_of_int st.cas_bytes /. (1024.0 *. 1024.0));
  if st.top_rules <> [] then begin
    Printf.printf "\nTop rules by duration:\n";
    List.iter (fun (r : Trace.rule_record) ->
      Printf.printf "  %6d ms  %7d KiB  %s\n" r.duration_ms r.peak_rss_kb r.rule_key
    ) st.top_rules
  end;
  if st.top_execs <> [] then begin
    Printf.printf "\nTop execs by duration:\n";
    List.iter (fun (e : Trace.exec_record) ->
      Printf.printf "  %6d ms  %7d KiB  [%s]\n" e.duration_ms e.peak_rss_kb e.tag
    ) st.top_execs
  end

let print_gc ?(state_dir = ".ravel") ?(prune = true) () =
  let r = Handlers.gc ~state_dir ~prune () in
  let mb b = float_of_int b /. (1024.0 *. 1024.0) in
  Printf.printf "Live blobs : %d (%.2f MiB)\n" r.live_blobs (mb r.live_bytes);
  Printf.printf "Dead blobs : %d (%.2f MiB)\n" r.dead_blobs (mb r.dead_bytes);
  if r.pruned then Printf.printf "%s %d unreferenced CAS objects.\n" (col_green "Pruned") r.dead_blobs
  else if r.dead_blobs > 0 then Printf.printf "%s\n" (col_dim "Dry-run: dead CAS objects kept.")

let builtin_cmds = [
  ("build",    "build [target]",     "Build target incrementally (default)");
  ("test",     "test [filter]",      "Run project test suite or filtered tests");
  ("watch",    "watch [target]",     "Watch audited inputs + Ravel.ml and rebuild on change");
  ("dry-run",  "dry-run [target]",   "Print planned exec commands without running subprocesses");
  ("why",      "why [target]",       "Explain which inputs/deps cause target to rebuild");
  ("audit",    "audit [target]",     "Print reachable rules, binaries, files, and env keys");
  ("trust",    "trust [target]",     "Inspect TCB boundaries, admits, axioms, and lax flags");
  ("perf",     "perf [target]",      "Analyze DAG critical path and diff against saved baseline");
  ("baseline", "baseline [cmd]",     "Save or clear performance baseline (save|clear)");
  ("replay",   "replay [target]",    "Rebuild uncached from scratch and verify determinism");
  ("graph",    "graph [target]",     "Emit Graphviz DOT dependency graph to stdout");
  ("stats",    "stats",              "Show trace duration/RSS telemetry and CAS usage summary");
  ("gc",       "gc [--dry-run]",     "Prune unreferenced CAS blobs (auto-runs after build)");
  ("trace",    "trace [filter]",     "Verify CAS/trace integrity and inspect last flight log");
  ("debug",    "debug [filter]",     "Alias for 'trace'");
]

let known_cmds = List.map (fun (n, _, _) -> n) builtin_cmds

let option_specs = [
  ("-j, --jobs N",             "Max concurrent jobs");
  ("--state-dir DIR",          "State/CAS directory (default: .ravel)");
  ("--no-shared-cas",          "Disable ~/.cache/ravel/shared cross-project cache");
  ("--perma-dir DIR",          "Permanent directory to store/reuse F* .checked files");
  ("--perma PATTERN",          "Auto-store/reuse .checked files matching PATTERN (repeatable)");
  ("--refresh-perma",          "Re-verify and overwrite .checked files in --perma-dir");
  ("--list",                   "List available tests (for test)");
  ("-f, --force",              "Force re-running tests even if cached (for test)");
  ("-t, --tag TAG",            "Filter tests by tag name (e.g. -t proof, -t sema)");
  ("--dry-run",                "Report dead CAS blobs without deleting (for gc)");
  ("--prune",                  "Prune dead CAS blobs (default for gc)");
  ("--strict",                 "Fail if any proof holes or lax flags are found (trust)");
  ("--deep",                   "Run F* --report_assumes & --custard_warn_any checks (trust)");
  ("--fail-on-regression PCT", "Fail perf if any step regressed >= PCT%");
  ("--queries",                "Show slowest per-VC SMT queries in perf");
  ("--brittle",                "Sort queries by rlimit headroom usage instead of time");
  ("--limit N",                "Max queries to display (default: 20)");
  ("--runs N",                 "Number of parallel seed sweeps (default: 6, quake)");
  ("-v, --verbose",            "Stream full compiler/tool output and cache hits");
  ("--trace",                  "Stream live cache hit/miss, cutoff, and materialization trace");
  ("-q, --quiet",              "Suppress progress and summary output");
  ("-h, --help",               "Show this help and exit");
]

type verbosity = Quiet | Normal | Verbose

type diag_renderer = {
  diag_name : string;
  is_warning : string -> bool option;
  format_line : string -> bool -> string option option;
  render_failure : prog:string -> args:string list -> code:int -> stderr:string -> already_streamed:bool -> bool;
}

let diag_renderers : diag_renderer list ref = ref []
let register_diag_renderer r = diag_renderers := !diag_renderers @ [r]

type cmd_context = {
  reg : Sched.registry;
  config : Sched.config;
  state_dir : string;
  default_target : string;
  targets : string list;
  verbosity : verbosity;
  trace_mode : bool;
  limit : int;
  runs : int;
  strict : bool;
  deep : bool;
  queries_mode : bool;
  brittle_mode : bool;
  fail_reg : float option;
  on_event : Sched.event -> unit;
  clear_status : unit -> unit;
  flush_line_buf : unit -> unit;
}

type cli_command = {
  cmd_names : string list;
  cmd_usage : string;
  cmd_run : cmd_context -> unit;
}

let registered_commands : cli_command list ref = ref []
let register_command c = registered_commands := !registered_commands @ [c]
let find_registered_cmd name =
  List.find_opt (fun c -> List.mem name c.cmd_names) !registered_commands

let print_help ?reg ~default_target ?cmd () =
  match cmd with
  | Some c ->
    (match List.find_opt (fun (n, _, _) -> n = c) builtin_cmds with
    | Some (_, usage, desc) ->
      Printf.printf "%s\n\n  %s  %s\n" (col_bold "Usage:") (col_cyan usage) desc
    | None ->
      match find_registered_cmd c with
      | Some rc -> Printf.printf "%s\n\n  %s\n" (col_bold "Usage:") rc.cmd_usage
      | None ->
        Printf.printf "%s %s\n" (col_bold "ravel") (col_dim ("(unknown command: " ^ c ^ ")")))
  | None ->
    Printf.printf "%s %s\n\n" (col_bold "ravel") (col_dim ("(default target: " ^ default_target ^ ")"));
    Printf.printf "%s\n  ravel <command> [options] [target]\n\n" (col_bold "USAGE:");
    Printf.printf "%s\n" (col_bold "COMMANDS:");
    List.iter (fun (_, usage, desc) ->
      Printf.printf "  %s %s\n" (col_cyan (Printf.sprintf "%-18s" usage)) desc
    ) builtin_cmds;
    List.iter (fun rc ->
      Printf.printf "  %s\n" rc.cmd_usage
    ) !registered_commands;
    (match reg with
    | Some r ->
      let rules =
        Sched.list_rules r
        |> List.filter (fun k ->
          not (String.starts_with ~prefix:"test:" k)
          && not (String.ends_with ~suffix:".o" k))
      in
      if rules <> [] then begin
        let max_show = 16 in
        let shown = if List.length rules > max_show then List.filteri (fun i _ -> i < max_show) rules else rules in
        Printf.printf "\n%s (%d):\n  %s%s\n"
          (col_bold "PROJECT TARGETS")
          (List.length rules)
          (String.concat ", " shown)
          (if List.length rules > max_show then Printf.sprintf ", ... (+%d more)" (List.length rules - max_show) else "")
      end
    | None -> ());
    Printf.printf "\n%s\n" (col_bold "OPTIONS:");
    List.iter (fun (flag, desc) ->
      Printf.printf "  %-26s %s\n" flag desc
    ) option_specs;
    Printf.printf "\n%s\n" (col_dim "Tip: file targets (.fst, .fsti, .csm) resolve without needing 'fstar:' or 'csm:' prefixes.")

let resolve_cli_target reg t =
  if Option.is_some (Sched.resolve_rule_opt reg t) then t
  else if String.contains t ':' then t
  else
    let candidates =
      if String.ends_with ~suffix:".fst" t || String.ends_with ~suffix:".fsti" t then
        ["fstar:" ^ t]
      else if String.ends_with ~suffix:".csm" t then
        ["csm:" ^ t; "csm-check:" ^ t]
      else
        ["fstar:" ^ t; "csm:" ^ t; "csm-check:" ^ t]
    in
    match List.find_opt (fun k -> Option.is_some (Sched.resolve_rule_opt reg k)) candidates with
    | Some resolved -> resolved
    | None -> t

type perf_hook = {
  on_perf_queries : cmd_context -> bool;
  on_perf_summary : state_dir:string -> target:string -> unit;
}

let perf_hooks : perf_hook list ref = ref []
let register_perf_hook h = perf_hooks := !perf_hooks @ [h]

let contains_sub s sub =
  let slen = String.length s in
  let sublen = String.length sub in
  if sublen = 0 then true
  else if sublen > slen then false
  else
    let rec check i =
      if i + sublen > slen then false
      else if String.sub s i sublen = sub then true
      else check (i + 1)
    in
    check 0

let shorten_path p =
  let cwd = try Sys.getcwd () ^ "/" with _ -> "" in
  if cwd <> "" && String.starts_with ~prefix:cwd p then
    String.sub p (String.length cwd) (String.length p - String.length cwd)
  else p

let is_warning_line line =
  let rec check = function
    | [] ->
      contains_sub line "Warning "
      || contains_sub line "warning:"
      || contains_sub line "Alert "
    | r :: rest ->
      (match r.is_warning line with
      | Some b -> b
      | None -> check rest)
  in
  check !diag_renderers

let count_warnings text =
  String.split_on_char '\n' text
  |> List.fold_left (fun acc line -> if is_warning_line line then acc + 1 else acc) 0

let fmt_outputs outs =
  match outs with
  | [] -> "<exec>"
  | [p] -> Filename.basename p
  | p :: rest -> Printf.sprintf "%s (+%d)" (Filename.basename p) (List.length rest)

let fmt_mem_kb kb =
  if kb <= 0 then ""
  else if kb >= 1024 * 1024 then Printf.sprintf "%.1f GiB" (float_of_int kb /. 1048576.0)
  else Printf.sprintf "%d MiB" (max 1 (kb / 1024))

let make_reporter ?(stream_tag_opt = None) ?(suppress_tags = []) ?(trace_mode = false) ~verbosity () =
  let is_tty = Unix.isatty Unix.stdout in
  let has_status = ref false in
  let line_buf = ref "" in
  let job_bufs : (string * string list, Buffer.t) Hashtbl.t = Hashtbl.create 16 in
  let streamed_tags : (string, unit) Hashtbl.t = Hashtbl.create 8 in
  let clear_status () =
    if is_tty && !has_status then begin
      output_string Stdlib.stdout "\r\x1b[2K";
      flush Stdlib.stdout;
      has_status := false
    end
  in
  let print_line s =
    clear_status ();
    output_string Stdlib.stdout (s ^ "\n");
    flush Stdlib.stdout
  in
  let format_bar_line line is_err =
    let rec try_renderers = function
      | [] -> None
      | r :: rest ->
        (match r.format_line line is_err with
        | Some res -> Some res
        | None -> try_renderers rest)
    in
    match try_renderers !diag_renderers with
    | Some res -> res
    | None ->
      if is_warning_line line then Some (col_yellow ("  │ " ^ line))
      else if is_err && (contains_sub line "Error" || contains_sub line "error:" || contains_sub line "Fatal") then
        Some (col_red ("  │ " ^ line))
      else if is_err then Some (col_yellow "  │ " ^ line)
      else Some (col_dim "  │ " ^ line)
  in
  let print_prefixed tag text is_err =
    if text <> "" then begin
      let combined = !line_buf ^ text in
      let lines = String.split_on_char '\n' combined in
      let rec process = function
        | [] -> ()
        | [incomplete] -> line_buf := incomplete
        | line :: rest ->
          clear_status ();
          (match format_bar_line line is_err with
          | None -> ()
          | Some formatted ->
            Hashtbl.replace streamed_tags tag ();
            output_string Stdlib.stdout formatted;
            if not (String.ends_with ~suffix:"\n" formatted) then output_char Stdlib.stdout '\n';
            flush Stdlib.stdout);
          process rest
      in
      process lines
    end
  in
  let flush_line_buf () =
    if !line_buf <> "" then begin
      clear_status ();
      (match format_bar_line !line_buf false with
      | Some formatted ->
        output_string Stdlib.stdout formatted;
        if not (String.ends_with ~suffix:"\n" formatted) then output_char Stdlib.stdout '\n';
        flush Stdlib.stdout
      | None -> ());
      line_buf := ""
    end
  in
  let should_stream tag =
    match verbosity, stream_tag_opt with
    | Verbose, _ -> true
    | Normal, Some t when t = tag -> true
    | _ -> false
  in
  let append_job_buf tag outputs text =
    if text <> "" then begin
      let key = (tag, outputs) in
      let b =
        match Hashtbl.find_opt job_bufs key with
        | Some b -> b
        | None -> let b = Buffer.create 256 in Hashtbl.replace job_bufs key b; b
      in
      Buffer.add_string b text
    end
  in
  let on_event (ev : Sched.event) =
    match verbosity, ev with
    | Quiet, Sched.Exec_output { tag; stdout; stderr; _ } ->
      if stdout <> "" then print_prefixed tag stdout false;
      if stderr <> "" then print_prefixed tag stderr true
    | Quiet, _ -> ()
    | _, Sched.Exec_output { tag; outputs; stdout; stderr } ->
      if should_stream tag then begin
        if stdout <> "" then print_prefixed tag stdout false;
        if stderr <> "" then print_prefixed tag stderr true
      end else begin
        append_job_buf tag outputs stdout;
        append_job_buf tag outputs stderr
      end
    | _, Sched.Exec_started { tag; outputs; _ } ->
      if not (List.mem tag suppress_tags) then begin
        flush_line_buf ();
        print_line (Printf.sprintf "%s %-12s %s" tag_run ("(" ^ tag ^ ")") (fmt_outputs outputs))
      end
    | _, Sched.Exec_finished { tag; outputs; duration_ms; peak_rss_kb; _ } ->
      flush_line_buf ();
      (match Hashtbl.find_opt job_bufs (tag, outputs) with
      | None -> ()
      | Some b ->
        Hashtbl.remove job_bufs (tag, outputs);
        let text = Buffer.contents b in
        let wc = count_warnings text in
        if wc > 0 then
          print_line
            (Printf.sprintf "%s %-12s %s (%s)"
              tag_warn ("(" ^ tag ^ ")") (fmt_outputs outputs)
              (col_yellow (Printf.sprintf "%d warning%s; -v to show" wc (if wc = 1 then "" else "s")))));
      let rss = fmt_mem_kb peak_rss_kb in
      let meta =
        if rss = "" then Printf.sprintf "%.2fs" (float_of_int duration_ms /. 1000.0)
        else Printf.sprintf "%.2fs | %s" (float_of_int duration_ms /. 1000.0) rss
      in
      if not (List.mem tag suppress_tags) then
        print_line (Printf.sprintf "%s %-12s %s (%s)" tag_ok ("(" ^ tag ^ ")") (fmt_outputs outputs) (col_dim meta))
    | _, Sched.Exec_failed_ev { tag; prog; code } ->
      flush_line_buf ();
      let to_rm = ref [] in
      Hashtbl.iter (fun (t, outs) _ -> if t = tag then to_rm := (t, outs) :: !to_rm) job_bufs;
      List.iter (Hashtbl.remove job_bufs) !to_rm;
      print_line (Printf.sprintf "%s %-12s %s (exit %d)" tag_fail ("(" ^ tag ^ ")") prog code)
    | _, Sched.Trace_event { kind; key; detail } ->
      if trace_mode then begin
        flush_line_buf ();
        let badge = if use_color then "\x1b[1;35m[TRCE]\x1b[0m" else "[TRCE]" in
        print_line (Printf.sprintf "%s %-10s %-28s %s" badge kind key (col_dim detail))
      end
    | Verbose, Sched.Exec_cached { tag; outputs } ->
      flush_line_buf ();
      print_line (Printf.sprintf "%s %-12s %s" tag_hit ("(" ^ tag ^ ")") (fmt_outputs outputs))
    | _, Sched.Tick { running; queued; mem_avail_kb } when is_tty ->
      let running_desc =
        match running with
        | [] -> ""
        | [ (tag, outs, dt) ] ->
          Printf.sprintf " | %s:%s %.1fs" tag (fmt_outputs outs) dt
        | (t1, o1, dt1) :: (t2, o2, dt2) :: rest ->
          let extra = if rest = [] then "" else Printf.sprintf " (+%d)" (List.length rest) in
          Printf.sprintf " | %s:%s %.1fs, %s:%s %.1fs%s" t1 (fmt_outputs o1) dt1 t2 (fmt_outputs o2) dt2 extra
      in
      let q = if queued > 0 then Printf.sprintf " | %d queued" queued else "" in
      let status =
        Printf.sprintf "[ %d running%s | %s free%s ]"
          (List.length running) q (fmt_mem_kb mem_avail_kb) running_desc
      in
      let max_w = max 24 (Proc.term_width () - 1) in
      let status =
        if String.length status > max_w then String.sub status 0 (max_w - 3) ^ "..." else status
      in
      output_string Stdlib.stdout ("\r\x1b[2K" ^ col_dim status);
      flush Stdlib.stdout;
      has_status := true
    | _ -> ()
  in
  (on_event, clear_status, flush_line_buf, streamed_tags)

let render_exec_failure ~prog ~args ~code ~stderr ~already_streamed =
  if List.exists (fun r -> r.render_failure ~prog ~args ~code ~stderr ~already_streamed) !diag_renderers then ()
  else begin
    prerr_endline (Printf.sprintf "%s command failed (exit %d): %s" (col_red "ravel:") code (Filename.basename prog));
    if stderr <> "" && not already_streamed then begin
      String.split_on_char '\n' stderr
      |> List.iter (fun l ->
        if String.trim l <> "" then prerr_endline ("  │ " ^ l))
    end
  end

let run_tests ~config ~verbosity ~list_only ~force filter_opt reg =
  let all_tests = Sched.list_tests reg in
  if list_only then begin
    if all_tests = [] then print_endline "No tests registered."
    else begin
      Printf.printf "%s (%d):\n" (col_bold "Available tests") (List.length all_tests);
      List.iter (fun (t : Sched.test_entry) ->
        let tags_str = if t.test_tags = [] then "" else col_dim (" [" ^ String.concat ", " t.test_tags ^ "]") in
        Printf.printf "  %-24s%s\n" t.test_name tags_str
      ) all_tests
    end
  end else
    let selected =
      match filter_opt with
      | None -> all_tests
      | Some f ->
        let matched =
          List.filter (fun (t : Sched.test_entry) ->
            t.test_name = f
            || List.mem f t.test_tags
            || (String.starts_with ~prefix:"test:" t.test_key && t.test_key = f)
            || contains_sub t.test_name f
          ) all_tests
        in
        if matched <> [] then matched
        else if Option.is_some (Sched.resolve_rule_opt reg f) then
          [{ Sched.test_name = f; test_key = f; test_tags = [] }]
        else []
    in
    if selected = [] then begin
      match filter_opt with
      | Some f ->
        prerr_endline (Printf.sprintf "ravel test: no tests matching %S" f);
        exit 1
      | None ->
        prerr_endline "ravel test: no tests registered in Ravel.ml (use Sched.add_test or add a \"test\" rule)";
        exit 1
    end;
    let total = List.length selected in
    if verbosity <> Quiet then
      Printf.printf "%s %d test%s...\n%!" (col_bold "Running") total (if total = 1 then "" else "s");
    let passed = ref 0 in
    let failed = ref 0 in
    let t_start = Unix.gettimeofday () in
    (match selected with
    | [t] ->
      let t0 = Unix.gettimeofday () in
      let on_event, clear_status, flush_line_buf, streamed_tags = make_reporter ~stream_tag_opt:(Some "test") ~verbosity () in
      if verbosity <> Quiet then
        Printf.printf "  %s %s\n%!" tag_run t.test_name;
      (try
        let force_tags = if force then ["test"] else [] in
        let res = Sched.run ~config ~force_tags ~on_event reg t.test_key in
        flush_line_buf ();
        clear_status ();
        let dt = Unix.gettimeofday () -. t0 in
        incr passed;
        let cached_str = if res.execs_run = 0 then col_dim " | cached" else "" in
        if verbosity <> Quiet then
          Printf.printf "  %s %-32s (%s%s)\n%!" tag_pass t.test_name (Printf.sprintf "%.2fs" dt) cached_str
      with
      | Sys.Break ->
        flush_line_buf ();
        clear_status ();
        prerr_endline "\nravel test: interrupted";
        exit 130
      | Sched.Exec_failed { prog; args; code; stderr } ->
        flush_line_buf ();
        clear_status ();
        incr failed;
        let dt = Unix.gettimeofday () -. t0 in
        Printf.printf "  %s %-32s (%s | exit %d)\n%!"
          tag_fail t.test_name (Printf.sprintf "%.2fs" dt) code;
        let already_streamed = Hashtbl.length streamed_tags > 0 && verbosity = Verbose in
        render_exec_failure ~prog ~args ~code ~stderr ~already_streamed;
        flush Stdlib.stderr
      | Sched.Exec_signaled { prog; signal; stderr } ->
        flush_line_buf ();
        clear_status ();
        incr failed;
        let dt = Unix.gettimeofday () -. t0 in
        Printf.printf "  %s %-32s (%s | signal %d)\n%!"
          tag_fail t.test_name (Printf.sprintf "%.2fs" dt) signal;
        let already_streamed = Hashtbl.length streamed_tags > 0 && verbosity = Verbose in
        if stderr <> "" && not already_streamed then begin
          prerr_endline (Printf.sprintf "ravel: command killed by signal %d: %s" signal prog);
          String.split_on_char '\n' stderr
          |> List.iter (fun l ->
            if String.trim l <> "" then prerr_endline ("  │ " ^ l));
          flush Stdlib.stderr
        end
      | exn ->
        flush_line_buf ();
        clear_status ();
        incr failed;
        Printf.printf "  %s %-32s (%s)\n%!" tag_fail t.test_name (Printexc.to_string exn))
    | many ->
      let suppress_tags = if verbosity = Verbose then [] else ["test"] in
      let base_on_event, clear_status, flush_line_buf, streamed_tags = make_reporter ~stream_tag_opt:None ~suppress_tags ~verbosity () in
      let cached_keys : (string, bool) Hashtbl.t = Hashtbl.create 32 in
      let on_event ev =
        (match ev with
        | Sched.Rule_done { key; cached; _ } -> Hashtbl.replace cached_keys key cached
        | _ -> ());
        base_on_event ev
      in
      let failures : (Sched.test_entry * exn * float) list ref = ref [] in
      let synth = "__cli_parallel_tests__" in
      Sched.add_rule reg synth (fun () ->
        let arts =
          Effects.par_map (fun (t : Sched.test_entry) ->
            let t0 = Unix.gettimeofday () in
            match Effects.need t.test_key with
            | art ->
              let dt = Unix.gettimeofday () -. t0 in
              incr passed;
              clear_status ();
              let is_cached = Option.value (Hashtbl.find_opt cached_keys t.test_key) ~default:false in
              let cached_str = if is_cached then col_dim " | cached" else "" in
              if verbosity <> Quiet then
                Printf.printf "  %s %-32s (%s%s)\n%!" tag_pass t.test_name (Printf.sprintf "%.2fs" dt) cached_str;
              art
            | exception exn ->
              let dt = Unix.gettimeofday () -. t0 in
              incr failed;
              failures := (t, exn, dt) :: !failures;
              clear_status ();
              (match exn with
              | Sched.Exec_failed { code; _ } ->
                Printf.printf "  %s %-32s (%s | exit %d)\n%!" tag_fail t.test_name (Printf.sprintf "%.2fs" dt) code
              | Sched.Exec_signaled { signal; _ } ->
                Printf.printf "  %s %-32s (%s | signal %d)\n%!" tag_fail t.test_name (Printf.sprintf "%.2fs" dt) signal
              | _ ->
                Printf.printf "  %s %-32s (%s)\n%!" tag_fail t.test_name (Printexc.to_string exn));
              Artifact.virtual_ ("__test_fail_" ^ t.test_name) []
          ) many
        in
        Artifact.virtual_ synth arts);
      (try
        let force_tags = if force then ["test"] else [] in
        ignore (Sched.run ~config ~force_tags ~on_event reg synth);
        flush_line_buf ();
        clear_status ()
      with Sys.Break ->
        flush_line_buf ();
        clear_status ();
        prerr_endline "\nravel test: interrupted";
        exit 130);
      let grouped_failures =
        let tbl = Hashtbl.create 16 in
        let order = ref [] in
        List.iter (fun ((t : Sched.test_entry), exn, dt) ->
          let key =
            match exn with
            | Sched.Exec_failed { prog; args; code; stderr } ->
              `Exec_failed (prog, args, code, stderr)
            | Sched.Exec_signaled { prog; signal; stderr } ->
              `Exec_signaled (prog, signal, stderr)
            | other ->
              `Other (Printexc.to_string other)
          in
          match Hashtbl.find_opt tbl key with
          | Some (names, e, min_dt) ->
            Hashtbl.replace tbl key (t.test_name :: names, e, min min_dt dt)
          | None ->
            order := key :: !order;
            Hashtbl.replace tbl key ([t.test_name], exn, dt)
        ) (List.rev !failures);
        List.rev !order
        |> List.map (fun k ->
             let names, exn, dt = Hashtbl.find tbl k in
             (List.rev names, exn, dt))
      in
      List.iter (fun (names, exn, _) ->
        let label = String.concat ", " names in
        match exn with
        | Sched.Exec_failed { prog; args; code; stderr } ->
          Printf.printf "\n  %s %s:\n%!" (col_red "▸") label;
          let already_streamed = Hashtbl.length streamed_tags > 0 && verbosity = Verbose in
          render_exec_failure ~prog ~args ~code ~stderr ~already_streamed;
          flush Stdlib.stderr
        | Sched.Exec_signaled { prog; signal; stderr } ->
          Printf.printf "\n  %s %s:\n%!" (col_red "▸") label;
          prerr_endline (Printf.sprintf "ravel: command killed by signal %d: %s" signal prog);
          let already_streamed = Hashtbl.length streamed_tags > 0 && verbosity = Verbose in
          if stderr <> "" && not already_streamed then begin
            String.split_on_char '\n' stderr
            |> List.iter (fun l ->
              if String.trim l <> "" then prerr_endline ("  │ " ^ l))
          end;
          flush Stdlib.stderr
        | _ ->
          let detail = Printexc.to_string exn in
          if detail <> "" then begin
            Printf.printf "\n  %s %s output:\n" (col_red "▸") label;
            String.split_on_char '\n' detail
            |> List.iter (fun l -> if l <> "" then Printf.printf "  %s %s\n" (col_red "│") l)
          end
      ) grouped_failures);
    let total_dt = Unix.gettimeofday () -. t_start in
    if verbosity <> Quiet then begin
      let status_tag = if !failed = 0 then col_green "OK" else col_red "FAILED" in
      Printf.printf "\n%s %s. %d passed; %d failed (%s total)\n\n%!"
        (col_bold "Test result:") status_tag !passed !failed (Printf.sprintf "%.2fs" total_dt)
    end;
    if !failed > 0 then exit 1

let snapshot_files paths =
  List.filter_map (fun path ->
    try
      let st = Unix.stat path in
      Some (path, st.Unix.st_mtime, st.Unix.st_size)
    with Unix.Unix_error _ -> Some (path, -1.0, -1)
  ) paths

let find_changed prev cur =
  let tbl = Hashtbl.create 64 in
  List.iter (fun (p, m, sz) -> Hashtbl.replace tbl p (m, sz)) prev;
  List.filter_map (fun (p, m, sz) ->
    match Hashtbl.find_opt tbl p with
    | Some (m0, sz0) when m0 = m && sz0 = sz -> None
    | _ -> Some p
  ) cur

let is_watchable_source p =
  not (String.starts_with ~prefix:"dist/" p)
  && not (String.starts_with ~prefix:".cache/" p)
  && not (String.starts_with ~prefix:".ravel/" p)
  && not (String.starts_with ~prefix:"_build/" p)
  && not (String.starts_with ~prefix:"target/" p)
  && not (String.starts_with ~prefix:"/" p)

let run_watch ~config ~on_event ~clear_status ~flush_line_buf ~streamed_tags ~verbosity ~state_dir:_ reg target =
  let manifest_files =
    let top = ["Ravel.ml"; "build.ml"] |> List.filter Sys.file_exists in
    let helpers =
      if Sys.file_exists "ravel" && Sys.is_directory "ravel" then
        Sys.readdir "ravel"
        |> Array.to_list
        |> List.filter (fun n -> String.ends_with ~suffix:".ml" n || String.ends_with ~suffix:".mli" n)
        |> List.sort String.compare
        |> List.map (Filename.concat "ravel")
        |> List.filter (fun p -> Sys.file_exists p && not (Sys.is_directory p))
      else []
    in
    top @ helpers
  in
  let collect_watch_paths () =
    try
      let rep = Handlers.audit reg target in
      let src_files = List.filter is_watchable_source rep.files_read in
      let src_dirs =
        List.filter_map (fun p ->
          let d = Filename.dirname p in
          if d = "." || d = "" || not (is_watchable_source d) then None else Some d
        ) src_files
      in
      let helper_dir = if Sys.file_exists "ravel" && Sys.is_directory "ravel" then ["ravel"] else [] in
      let all = manifest_files @ helper_dir @ src_files @ src_dirs in
      let seen = Hashtbl.create 64 in
      List.filter (fun p ->
        if Hashtbl.mem seen p then false
        else (Hashtbl.replace seen p (); true)
      ) all
    with _ -> manifest_files
  in
  let watch_paths = ref (collect_watch_paths ()) in
  let prev_snap = ref (snapshot_files !watch_paths) in
  let run_once () =
    Hashtbl.clear streamed_tags;
    let t0 = Unix.gettimeofday () in
    let aborted_changed = ref [] in
    let should_abort () =
      let cur = snapshot_files !watch_paths in
      let ch = find_changed !prev_snap cur in
      if ch <> [] then (aborted_changed := ch; true) else false
    in
    (try
      let res = Sched.run ~config ~on_event ~should_abort reg target in
      flush_line_buf ();
      clear_status ();
      let dt = Unix.gettimeofday () -. t0 in
      if verbosity <> Quiet then begin
        match res.artifact.kind with
        | Artifact.Virtual ->
          Printf.printf "Built %s (%.2fs, %d execs, %d cache hits)\n%!"
            target dt res.execs_run res.cache_hits
        | Artifact.File | Artifact.Dir_tree ->
          Printf.printf "Built %s -> %s (%.2fs, %d execs, %d cache hits)\n%!"
            target res.artifact.path dt res.execs_run res.cache_hits
      end;
      false
    with
    | Sched.Build_aborted ->
      flush_line_buf ();
      clear_status ();
      Printf.printf "\n%s change detected during build (%s); cancelling & restarting...\n%!"
        (col_yellow "[watch]") (String.concat ", " !aborted_changed);
      true
    | Sys.Break -> raise Sys.Break
    | Sched.Exec_failed { prog; args; code; stderr } ->
      flush_line_buf ();
      clear_status ();
      let already_streamed = Hashtbl.length streamed_tags > 0 && verbosity = Verbose in
      render_exec_failure ~prog ~args ~code ~stderr ~already_streamed;
      flush Stdlib.stderr;
      false
    | Sched.Exec_signaled { prog; signal; stderr } ->
      flush_line_buf ();
      clear_status ();
      prerr_endline (Printf.sprintf "ravel: command killed by signal %d: %s" signal prog);
      let already_streamed = Hashtbl.length streamed_tags > 0 && verbosity = Verbose in
      if stderr <> "" && not already_streamed then begin
        String.split_on_char '\n' stderr
        |> List.iter (fun l ->
          if String.trim l <> "" then prerr_endline ("  │ " ^ l))
      end;
      flush Stdlib.stderr;
      false
    | Failure msg ->
      flush_line_buf ();
      clear_status ();
      prerr_endline ("ravel: error: " ^ msg);
      false)
  in
  let initial_aborted = ref (run_once ()) in
  watch_paths := collect_watch_paths ();
  if not !initial_aborted then
    prev_snap := snapshot_files !watch_paths;
  Printf.printf "[watch] watching %d source paths (Ctrl-C to stop)...\n%!"
    (List.length !watch_paths);
  while true do
    let was_aborted = !initial_aborted in
    initial_aborted := false;
    if not was_aborted then Unix.sleepf 0.25;
    let cur_snap = snapshot_files !watch_paths in
    let changed = find_changed !prev_snap cur_snap in
    if changed <> [] || was_aborted then begin
      Unix.sleepf 0.15;
      let cur_snap2 = snapshot_files !watch_paths in
      let changed2 = find_changed !prev_snap cur_snap2 in
      prev_snap := cur_snap2;
      if List.exists (fun p -> List.mem p manifest_files || p = "ravel") changed2 then begin
        Printf.printf "[watch] manifest changed (%s); reloading...\n%!" (String.concat ", " changed2);
        exit 75
      end;
      if not was_aborted && changed2 <> [] then
        Printf.printf "\n[watch] changed: %s\n%!" (String.concat ", " changed2);
      let aborted_again = run_once () in
      initial_aborted := aborted_again;
      watch_paths := collect_watch_paths ();
      if not aborted_again then prev_snap := snapshot_files !watch_paths
    end
  done

let main reg ~default_target =
  let args = Array.to_list Sys.argv |> List.tl in
  let state_dir = ref ".ravel" in
  let jobs = ref None in
  let prune = ref true in
  let verbosity = ref Normal in
  let trace_mode = ref false in
  let list_tests = ref false in
  let force = ref (
    match Sys.getenv_opt "CAUSM_FORCE" with
    | Some ("1" | "true" | "yes") -> true
    | _ -> false
  ) in
  let strict = ref false in
  let deep = ref false in
  let fail_reg = ref None in
  let queries_mode = ref false in
  let brittle_mode = ref false in
  let limit = ref 20 in
  let runs = ref 6 in
  let perma_pats = ref [] in
  let pos = ref [] in
  let rec parse = function
    | [] -> ()
    | ("-h" | "--help") :: _ ->
      print_help ~reg ~default_target ();
      exit 0
    | "help" :: c :: _ ->
      print_help ~reg ~default_target ~cmd:c ();
      exit 0
    | "help" :: [] ->
      print_help ~reg ~default_target ();
      exit 0
    | "--state-dir" :: d :: rest -> state_dir := d; parse rest
    | ("-j" | "--jobs") :: n :: rest ->
      (match int_of_string_opt n with
      | Some j when j > 0 -> jobs := Some j; parse rest
      | _ -> prerr_endline ("ravel: invalid job count: " ^ n); exit 2)
    | "--prune" :: rest -> prune := true; parse rest
    | "--dry-run" :: rest -> prune := false; parse rest
    | "--no-shared-cas" :: rest -> Unix.putenv "RAVEL_SHARED_CAS" "off"; parse rest
    | "--perma-dir" :: d :: rest -> Unix.putenv "RAVEL_PERMA_DIR" d; parse rest
    | "--perma-dir" :: [] -> prerr_endline "ravel: --perma-dir requires an argument"; exit 2
    | "--perma" :: pat :: rest -> perma_pats := pat :: !perma_pats; parse rest
    | "--perma" :: [] -> prerr_endline "ravel: --perma requires an argument"; exit 2
    | "--refresh-perma" :: rest -> Unix.putenv "RAVEL_REFRESH_PERMA" "1"; parse rest
    | ("-v" | "--verbose") :: rest -> verbosity := Verbose; parse rest
    | "--trace" :: rest -> trace_mode := true; parse rest
    | ("-q" | "--quiet") :: rest -> verbosity := Quiet; parse rest
    | "--list" :: rest -> list_tests := true; parse rest
    | ("-f" | "--force") :: rest -> force := true; parse rest
    | ("-t" | "--tag") :: tag :: rest -> pos := tag :: !pos; parse rest
    | ("-t" | "--tag") :: [] -> prerr_endline "ravel: --tag requires an argument"; exit 2
    | "--strict" :: rest -> strict := true; parse rest
    | "--deep" :: rest -> deep := true; parse rest
    | "--fail-on-regression" :: pct :: rest -> fail_reg := Some (float_of_string pct); parse rest
    | "--queries" :: rest -> queries_mode := true; parse rest
    | "--brittle" :: rest -> queries_mode := true; brittle_mode := true; parse rest
    | "--limit" :: n :: rest -> (match int_of_string_opt n with Some l when l > 0 -> limit := l; parse rest | _ -> prerr_endline ("ravel: invalid limit: " ^ n); exit 2)
    | "--runs" :: n :: rest -> (match int_of_string_opt n with Some r when r > 0 -> runs := r; parse rest | _ -> prerr_endline ("ravel: invalid runs: " ^ n); exit 2)
    | x :: _ when String.length x > 0 && x.[0] = '-' ->
      prerr_endline ("ravel: unknown option: " ^ x);
      exit 2
    | x :: rest -> pos := x :: !pos; parse rest
  in
  parse args;
  if !perma_pats <> [] then
    Unix.putenv "RAVEL_PERMA" (String.concat "," (List.rev !perma_pats));
  let is_known_cmd c = List.mem c known_cmds || Option.is_some (find_registered_cmd c) in
  let cmd, raw_targets =
    match List.rev !pos with
    | [] -> "build", [default_target]
    | [c] when is_known_cmd c -> c, [default_target]
    | c :: ts when is_known_cmd c -> c, ts
    | ts -> "build", ts
  in
  let targets =
    if cmd = "test" || cmd = "trace" || cmd = "debug" || cmd = "profile" || cmd = "quake" || cmd = "baseline" then raw_targets
    else List.map (resolve_cli_target reg) raw_targets
  in
  let target = List.hd targets in
  let mem_base = Mem.default_config () in
  let mem =
    match !jobs with
    | None -> mem_base
    | Some j -> { mem_base with max_cpus = max 1 j }
  in
  let config : Sched.config = { state_dir = !state_dir; mem } in
  let on_event, clear_status, flush_line_buf, streamed_tags = make_reporter ~trace_mode:!trace_mode ~verbosity:!verbosity () in
  try
    match cmd with
    | "test" ->
      let filter_opt = match targets with [t] when t <> default_target -> Some t | _ -> None in
      run_tests ~config ~verbosity:!verbosity ~list_only:!list_tests ~force:!force filter_opt reg
    | "build" ->
      let t0 = Unix.gettimeofday () in
      let run_target, display_label =
        match targets with
        | [t] -> t, t
        | _ ->
          let synth = "__cli_targets__" in
          Sched.add_phony reg synth targets;
          synth, String.concat ", " targets
      in
      let force_targets = if !force then targets else [] in
      let res = Sched.run ~config ~force_targets ~on_event reg run_target in
      flush_line_buf ();
      clear_status ();
      let dt = Unix.gettimeofday () -. t0 in
      if !verbosity <> Quiet then begin
        (match res.artifact.kind with
        | Artifact.Virtual ->
          Printf.printf "Built %s (%.2fs, %d execs, %d cache hits)\n%!"
            display_label dt res.execs_run res.cache_hits
        | Artifact.File | Artifact.Dir_tree ->
          Printf.printf "Built %s -> %s (%.2fs, %d execs, %d cache hits)\n%!"
            display_label res.artifact.path dt res.execs_run res.cache_hits)
      end;
      if res.execs_run > 0 then begin
        let g = Handlers.gc ~state_dir:!state_dir ~prune:true () in
        if g.dead_blobs > 0 && !verbosity <> Quiet then
          Printf.printf "  %s\n%!"
            (col_dim (Printf.sprintf "gc: pruned %d dead blob(s) (%.2f MiB)"
              g.dead_blobs (float_of_int g.dead_bytes /. (1024.0 *. 1024.0))))
      end
    | "watch" ->
      run_watch ~config ~on_event ~clear_status ~flush_line_buf ~streamed_tags ~verbosity:!verbosity ~state_dir:!state_dir reg target
    | "dry-run" ->
      let specs = Handlers.dry_run reg target in
      List.iter (fun (s : Effects.exec_spec) ->
        Printf.printf "[DRY-RUN] (%s) %s %s -> [%s]\n"
          s.tag s.prog (String.concat " " s.args) (String.concat ", " s.outputs)
      ) specs
    | "why" ->
      let reasons = Handlers.explain_why ~state_dir:!state_dir reg target in
      if reasons = [] then Printf.printf "%s: up-to-date\n" target
      else List.iter (fun r -> Printf.printf "%s\n" r) reasons
    | "baseline" ->
      (match targets with
      | ["clear"] ->
        let bp = Filename.concat !state_dir "baseline.snap" in
        if Sys.file_exists bp then (Unix.unlink bp; Printf.printf "Cleared %s\n" bp)
        else Printf.printf "No baseline saved (%s not found)\n" bp
      | _ ->
        let rc, ec = Trace.save_baseline !state_dir in
        Printf.printf "Saved baseline -> %s/baseline.snap (%d rules, %d execs)\n" !state_dir rc ec)
    | "perf" when !queries_mode ->
      let ctx = {
        reg; config; state_dir = !state_dir; default_target; targets;
        verbosity = !verbosity; trace_mode = !trace_mode;
        limit = !limit; runs = !runs; strict = !strict; deep = !deep;
        queries_mode = !queries_mode; brittle_mode = !brittle_mode;
        fail_reg = !fail_reg; on_event; clear_status; flush_line_buf;
      } in
      if not (List.exists (fun (h : perf_hook) -> h.on_perf_queries ctx) !perf_hooks) then
        Printf.printf "No query profiler registered for this toolchain.\n"
    | "perf" ->
      let rep = Handlers.perf ~state_dir:!state_dir target in
      if rep.critical_path = [] && rep.total_work_ms = 0 then begin
        Printf.printf "No trace data for %S. Run 'ravel build' first.\n" target
      end else begin
        let par_x =
          if rep.critical_ms > 0 then float_of_int rep.total_work_ms /. float_of_int rep.critical_ms
          else 1.0
        in
        let tag_crit = if use_color then "\x1b[1;33m[CRIT]\x1b[0m" else "[CRIT]" in
        let make_bar pct =
          let width = 10 in
          let filled = int_of_float (Float.round (pct /. 100.0 *. float_of_int width)) |> max 0 |> min width in
          let buf = Buffer.create (width * 3) in
          for i = 0 to width - 1 do
            Buffer.add_string buf (if i < filled then "█" else "░")
          done;
          Buffer.contents buf
        in
        let pretty_key k =
          if String.starts_with ~prefix:"fstar:checked:" k then
            let p = String.sub k 14 (String.length k - 14) in
            Filename.basename p
          else k
        in
        Printf.printf "%s %s\n" (col_bold "Critical path:") target;
        Printf.printf "  %s %.2fs  %s  %s %.2fs  %s  %s %.2fx\n\n"
          (col_dim "critical:") (float_of_int rep.critical_ms /. 1000.0)
          (col_dim "|")
          (col_dim "work:") (float_of_int rep.total_work_ms /. 1000.0)
          (col_dim "|")
          (col_dim "concurrency:") par_x;
        List.iter (fun (st : Handlers.crit_step) ->
          let pct =
            if rep.critical_ms > 0 then (float_of_int st.self_ms /. float_of_int rep.critical_ms) *. 100.0
            else 0.0
          in
          let rss = fmt_mem_kb st.peak_rss_kb in
          let rss_col = if rss = "" then "   -   " else Printf.sprintf "%7s" rss in
          Printf.printf "  %s %5.1f%%  %s  %6.2fs %s  %s\n"
            tag_crit pct (col_yellow (make_bar pct))
            (float_of_int st.self_ms /. 1000.0)
            (col_dim ("| " ^ rss_col))
            (pretty_key st.rule_key)
        ) rep.critical_path;
        List.iter (fun (h : perf_hook) -> h.on_perf_summary ~state_dir:!state_dir ~target) !perf_hooks;
        Printf.printf "\n%s\n" (col_bold "Baseline diff:");
        if not rep.has_baseline then
          Printf.printf "  %s\n" (col_dim "(no baseline saved; run 'ravel baseline save')")
        else if rep.regressions = [] && rep.improvements = [] then
          Printf.printf "  %s %s\n" (col_green "✓") (col_dim "No regressions >= 20% (& >= 100ms)")
        else begin
          List.iter (fun (d : Handlers.diff_entry) ->
            Printf.printf "  %s %-36s %.2fs -> %.2fs (%s)\n"
              (col_red "▲") (pretty_key d.diff_key)
              (float_of_int d.old_ms /. 1000.0)
              (float_of_int d.new_ms /. 1000.0)
              (col_red (Printf.sprintf "%+.1f%%" d.pct_ms))
          ) rep.regressions;
          List.iter (fun (d : Handlers.diff_entry) ->
            Printf.printf "  %s %-36s %.2fs -> %.2fs (%s)\n"
              (col_green "▼") (pretty_key d.diff_key)
              (float_of_int d.old_ms /. 1000.0)
              (float_of_int d.new_ms /. 1000.0)
              (col_green (Printf.sprintf "%.1f%%" d.pct_ms))
          ) rep.improvements;
          (match !fail_reg with
          | Some lim ->
            let tripped = List.filter (fun (d : Handlers.diff_entry) -> d.pct_ms >= lim) rep.regressions in
            if tripped <> [] then exit 1
          | None -> ())
        end
      end
    | "replay" ->
      if !verbosity <> Quiet then
        Printf.printf "%s %s (pass 1 cached/reference -> pass 2 uncached)...\n%!"
          (col_bold "Replaying") target;
      let rep = Handlers.replay ~state_dir:!state_dir ~on_event reg target in
      flush_line_buf ();
      clear_status ();
      let total = List.length rep.items in
      let mismatches = List.filter (fun (it : Handlers.replay_item) -> not it.deterministic) rep.items in
      let short12 d = String.sub (Digest.to_hex d) 0 12 in
      Printf.printf "\n%s (%d artifacts checked):\n" (col_bold "Determinism report") total;
      List.iter (fun (it : Handlers.replay_item) ->
        if it.deterministic then begin
          if !verbosity = Verbose then
            Printf.printf "  %s %s  %s\n" tag_pass it.path (col_dim (short12 it.hash_a))
        end else
          Printf.printf "  %s %s  %s != %s\n"
            tag_fail it.path (col_dim (short12 it.hash_a)) (col_red (short12 it.hash_b))
      ) rep.items;
      if rep.all_deterministic then
        Printf.printf "  %s %s\n" (col_green "✓")
          (col_green (Printf.sprintf "DETERMINISTIC (%d/%d outputs bit-for-bit identical)" total total))
      else begin
        Printf.printf "  %s %s\n" (col_red "✗")
          (col_red (Printf.sprintf "NON-DETERMINISTIC (%d/%d outputs differed)" (List.length mismatches) total));
        exit 1
      end
    | "trust" ->
      if !deep && !verbosity <> Quiet then
        Printf.printf "%s %s (--report_assumes + --custard_warn_any)...\n%!"
          (col_bold "Running deep trust audit:") target;
      let rep = Handlers.trust ~deep:!deep ~config reg target in
      let hole_count = List.length rep.proof_holes + List.length rep.flag_holes + List.length rep.erasure_warnings in
      let app_count = List.length rep.approved_holes in
      Printf.printf "%s (%d):\n" (col_bold "Verified proof modules") (List.length rep.verified_files);
      List.iter (fun f -> Printf.printf "  %s %s\n" (col_green "✓") f) rep.verified_files;
      Printf.printf "\n%s (%d):\n" (col_bold "Unverified TCB sources") (List.length rep.tcb_sources);
      if rep.tcb_sources = [] then Printf.printf "  %s\n" (col_dim "(none)")
      else List.iter (fun f -> Printf.printf "  %s %s\n" (col_yellow "•") f) rep.tcb_sources;
      Printf.printf "\n%s: %s\n" (col_bold "Toolchain TCB") (String.concat ", " rep.executables);
      if app_count > 0 then begin
        Printf.printf "\n%s (%d):\n" (col_bold "Approved axioms / holes") app_count;
        List.iter (fun (a : Handlers.approved_finding) ->
          let loc =
            if a.finding.line > 0 then Printf.sprintf "%s:%d" a.finding.file a.finding.line
            else a.finding.file
          in
          Printf.printf "  %s [%s] %s  %s\n"
            (col_yellow "✓") a.finding.kind loc (col_dim ("(" ^ a.reason ^ ")"))
        ) rep.approved_holes
      end;
      if rep.deep_checked then begin
        Printf.printf "\n%s (%d):\n" (col_bold "Custard type-erasure / 'any' warnings") (List.length rep.erasure_warnings);
        if rep.erasure_warnings = [] then
          Printf.printf "  %s\n" (col_green "0 'any' erasure coercions detected.")
        else
          List.iter (fun (w : Handlers.trust_finding) ->
            Printf.printf "  %s [%s] %s:%d  %s\n" (col_yellow "!") w.kind w.file w.line w.snippet
          ) rep.erasure_warnings
      end;
      Printf.printf "\n%s (%d):\n" (col_bold "Unapproved proof holes / lax flags") hole_count;
      if hole_count = 0 then
        Printf.printf "  %s\n" (col_green "0 unapproved holes or lax flags detected.")
      else begin
        List.iter (fun (h : Handlers.trust_finding) ->
          Printf.printf "  %s [%s] %s (%s)\n" (col_red "✗") h.kind h.file h.snippet
        ) rep.flag_holes;
        List.iter (fun (h : Handlers.trust_finding) ->
          Printf.printf "  %s [%s] %s:%d  %s\n" (col_red "✗") h.kind h.file h.line h.snippet
        ) (rep.proof_holes @ rep.erasure_warnings)
      end;
      let verdict =
        if hole_count > 0 then col_red (Printf.sprintf "UNVERIFIED HOLES (%d)" hole_count)
        else if app_count > 0 then col_green (Printf.sprintf "CLEAN WITH APPROVED AXIOMS (%d approved, 0 unapproved)" app_count)
        else col_green "CLEAN (0 holes)"
      in
      Printf.printf "\n%s %s\n" (col_bold "Trust verdict:") verdict;
      if !strict && hole_count > 0 then exit 1
    | "audit" ->
      let rep = Handlers.audit reg target in
      Printf.printf "Rules (%d):\n" (List.length rep.rules);
      List.iter (Printf.printf "  %s\n") rep.rules;
      Printf.printf "Executables (%d):\n" (List.length rep.executables);
      List.iter (Printf.printf "  %s\n") rep.executables;
      Printf.printf "Source/Input Files (%d):\n" (List.length rep.files_read);
      List.iter (Printf.printf "  %s\n") rep.files_read;
      Printf.printf "Oracles (%d): %s\n" (List.length rep.oracles) (String.concat ", " rep.oracles);
      Printf.printf "Env keys (%d): %s\n" (List.length rep.env_keys) (String.concat ", " rep.env_keys)
    | "graph" ->
      print_string (Handlers.dot reg target)
    | "stats" ->
      print_stats ~state_dir:!state_dir ()
    | "gc" ->
      print_gc ~state_dir:!state_dir ~prune:!prune ()
    | "trace" | "debug" ->
      let filter_opt = match targets with [t] when t <> default_target -> Some t | _ -> None in
      let ir = Handlers.verify_integrity ~state_dir:!state_dir ~check_cas_hashes:true () in
      Printf.printf "%s (rules: %d, execs: %d, CAS blobs verified: %d)\n"
        (col_bold "Self-audit:") ir.checked_rules ir.checked_execs ir.checked_blobs;
      Printf.printf "  workspace: %d match, %d drifted, %d missing\n"
        ir.workspace_matches ir.workspace_drifted ir.workspace_missing;
      let cas_errs = List.filter (fun (i : Handlers.integrity_issue) -> i.int_scope = "cas" || i.int_scope = "trace") ir.issues in
      let ws_errs = List.filter (fun (i : Handlers.integrity_issue) -> i.int_scope = "workspace") ir.issues in
      List.iter (fun (i : Handlers.integrity_issue) ->
        Printf.printf "  %s [%s] %s: %s\n" tag_fail i.int_scope i.int_target i.int_detail
      ) cas_errs;
      List.iter (fun (i : Handlers.integrity_issue) ->
        Printf.printf "  %s [%s] %s: %s\n" tag_warn i.int_scope i.int_target i.int_detail
      ) ws_errs;
      let lines = Handlers.read_flight_log ~state_dir:!state_dir () in
      let shown =
        match filter_opt with
        | None -> lines
        | Some flt ->
          let flt_lc = String.lowercase_ascii flt in
          List.filter (fun l -> contains_sub (String.lowercase_ascii l) flt_lc) lines
      in
      Printf.printf "\n%s (%d events%s):\n"
        (col_bold "Last build flight log")
        (List.length shown)
        (match filter_opt with Some f -> ", filter: " ^ f | None -> "");
      if shown = [] then
        Printf.printf "  %s\n" (col_dim "(no flight log recorded yet; run 'ravel build' first)")
      else
        List.iter (fun l -> Printf.printf "  %s\n" l) shown;
      if cas_errs <> [] then exit 1
    | other ->
      (match find_registered_cmd other with
      | Some cmd_def ->
        let ctx = {
          reg; config; state_dir = !state_dir; default_target; targets;
          verbosity = !verbosity; trace_mode = !trace_mode;
          limit = !limit; runs = !runs; strict = !strict; deep = !deep;
          queries_mode = !queries_mode; brittle_mode = !brittle_mode;
          fail_reg = !fail_reg; on_event; clear_status; flush_line_buf;
        } in
        cmd_def.cmd_run ctx
      | None ->
        print_help ~reg ~default_target ();
        exit 2)
  with
  | Sys.Break ->
    flush_line_buf ();
    clear_status ();
    prerr_endline "ravel: interrupted (killed active processes; saved completed trace)";
    exit 130
  | Sched.Exec_failed { prog; args; code; stderr } ->
    flush_line_buf ();
    clear_status ();
    let already_streamed = Hashtbl.length streamed_tags > 0 && !verbosity = Verbose in
    render_exec_failure ~prog ~args ~code ~stderr ~already_streamed;
    exit 1
  | Sched.Exec_signaled { prog; signal; stderr } ->
    flush_line_buf ();
    clear_status ();
    prerr_endline (Printf.sprintf "ravel: command killed by signal %d: %s" signal prog);
    if stderr <> "" then prerr_string stderr;
    exit 1
  | Sched.Write_conflict { path; prev_owner; prev_hash; new_owner; new_hash } ->
    flush_line_buf ();
    clear_status ();
    prerr_endline (Printf.sprintf "%s write/materialization conflict on %s" (col_red "ravel internal error:") path);
    prerr_endline (Printf.sprintf "  first writer : %s (%s)" prev_owner (String.sub (Digest.to_hex prev_hash) 0 12));
    prerr_endline (Printf.sprintf "  second writer: %s (%s)" new_owner (String.sub (Digest.to_hex new_hash) 0 12));
    prerr_endline "  tip: check overlapping outputs or an alias rule returning a stale need_cutoff artifact";
    exit 1
  | Sched.Cyclic_dependency cycle ->
    flush_line_buf ();
    clear_status ();
    prerr_endline ("ravel: cyclic dependency detected: " ^ String.concat " -> " cycle);
    exit 1
  | Sched.Missing_rule key ->
    flush_line_buf ();
    clear_status ();
    prerr_endline (Printf.sprintf "ravel: no rule registered for target %S" key);
    exit 1
  | Failure msg ->
    flush_line_buf ();
    clear_status ();
    prerr_endline ("ravel: error: " ^ msg);
    exit 1
