open Effect.Deep

exception Cyclic_dependency of string list
exception Build_aborted
exception Missing_rule of string
exception Exec_failed of { prog : string; args : string list; code : int; stderr : string }
exception Exec_signaled of { prog : string; signal : int; stderr : string }
exception Write_conflict of { path : string; prev_owner : string; prev_hash : Digest.t; new_owner : string; new_hash : Digest.t }

type test_entry = {
  test_name : string;
  test_key : string;
  test_tags : string list;
}

type trust_allow_rule = {
  allow_file : string;
  allow_kind : string option;
  allow_line : int option;
  reason : string;
}

type registry = {
  exact : (string, unit -> Artifact.t) Hashtbl.t;
  mutable matchers : (string -> (unit -> Artifact.t) option) list;
  oracles : (string, string -> string) Hashtbl.t;
  tests : (string, test_entry) Hashtbl.t;
  mutable trust_allows : trust_allow_rule list;
  tag_limits : (string, int) Hashtbl.t;
}

let create_registry () =
  { exact = Hashtbl.create 64; matchers = []; oracles = Hashtbl.create 16; tests = Hashtbl.create 16; trust_allows = []; tag_limits = Hashtbl.create 8 }

let add_rule reg key fn = Hashtbl.replace reg.exact key fn
let add_phony reg key deps = add_rule reg key (fun () -> Artifact.virtual_ key (Effects.par_map Effects.need deps))

let add_test reg ?(tags = []) name fn =
  let key = if String.starts_with ~prefix:"test:" name then name else "test:" ^ name in
  add_rule reg key fn;
  Hashtbl.replace reg.tests name { test_name = name; test_key = key; test_tags = tags }

let allow_trust reg ?kind ?line ~reason file =
  reg.trust_allows <- reg.trust_allows @ [{
    allow_file = file;
    allow_kind = kind;
    allow_line = line;
    reason;
  }]

let trust_allowlist reg = reg.trust_allows

let list_tests reg =
  let from_tests = Hashtbl.fold (fun _ t acc -> t :: acc) reg.tests [] in
  if from_tests <> [] then
    List.sort (fun a b -> String.compare a.test_name b.test_name) from_tests
  else
    let discovered = ref [] in
    Hashtbl.iter (fun k _ ->
      if k = "test" || k = "tests" then
        discovered := { test_name = k; test_key = k; test_tags = [] } :: !discovered
      else if String.starts_with ~prefix:"test:" k then
        let name = String.sub k 5 (String.length k - 5) in
        discovered := { test_name = name; test_key = k; test_tags = [] } :: !discovered
    ) reg.exact;
    List.sort (fun a b -> String.compare a.test_name b.test_name) !discovered
let add_matcher reg m = reg.matchers <- reg.matchers @ [m]
let add_oracle reg id fn = Hashtbl.replace reg.oracles id fn

let set_tag_limit reg tag max_concurrent =
  if max_concurrent <= 0 then Hashtbl.remove reg.tag_limits tag
  else Hashtbl.replace reg.tag_limits tag max_concurrent

let list_rules reg =
  Hashtbl.fold (fun k _ acc -> k :: acc) reg.exact []
  |> List.sort String.compare

let resolve_rule_opt reg key =
  match Hashtbl.find_opt reg.exact key with
  | Some fn -> Some fn
  | None ->
    let rec find = function
      | [] -> None
      | m :: rest -> (match m key with Some fn -> Some fn | None -> find rest)
    in
    find reg.matchers

let resolve_rule reg key =
  match resolve_rule_opt reg key with
  | Some fn -> fn
  | None -> raise (Missing_rule key)

type waiter = {
  caller_rule : string;
  caller_obs : Trace.dep_obs list ref;
  cutoff : bool;
  req_key : string;
  k : (Artifact.t, unit) continuation;
}

type node_state =
  | Running of waiter list ref
  | Done of Artifact.t
  | Failed of exn

type pending_exec = {
  spec : Effects.exec_spec;
  exec_key : Digest.t;
  rule_key : string;
  predicted_kb : int;
  slot_ms : int;
  obs_ref : Trace.dep_obs list ref;
  k : (Artifact.t list, unit) continuation;
}

type active_proc = {
  handle : Proc.handle;
  spec : Effects.exec_spec;
  exec_key : Digest.t;
  predicted_kb : int;
  start_time : float;
  obs_ref : Trace.dep_obs list ref;
  k : (Artifact.t list, unit) continuation;
}

type config = {
  state_dir : string;
  mem : Mem.config;
}

let default_config ?(state_dir = ".ravel") () =
  { state_dir; mem = Mem.default_config () }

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

let is_volatile_env_var k =
  k = "_" || k = "OLDPWD" || k = "PWD" || k = "SHLVL"
  || k = "TERM" || k = "COLORTERM" || k = "TTY" || k = "WINDOWID"
  || k = "PAGER" || k = "EDITOR" || k = "VISUAL"
  || k = "GIT_PAGER" || k = "GIT_EDITOR" || k = "LESS"
  || k = "MANPATH" || k = "LOGDIR" || k = "LOGNAME"
  || k = "HOST" || k = "HOSTNAME" || k = "DEFAULT_USER" || k = "ZSH"
  || k = "OPAM_LAST_ENV" || k = "OPAMNOENVNOTICE"
  || k = "CARGO_BUILD_JOBS"
  || k = "HISTFILE" || k = "HISTSIZE" || k = "SAVEHIST"
  || k = "LS_COLORS" || k = "LSCOLORS" || k = "EZA_COLORS" || k = "GREP_COLORS"
  || k = "NO_COLOR" || k = "CLICOLOR" || k = "CLICOLOR_FORCE" || k = "FORCE_COLOR"
  || k = "CARGO_TERM_COLOR"
  || k = "PS1" || k = "RPROMPT"
  || k = "DISPLAY" || k = "WAYLAND_DISPLAY" || k = "SESSION_MANAGER"
  || k = "DBUS_SESSION_BUS_ADDRESS" || k = "XDG_RUNTIME_DIR"
  || String.starts_with ~prefix:"SHELL" k
  || String.starts_with ~prefix:"TERMUX_" k
  || String.starts_with ~prefix:"TERM_" k
  || String.starts_with ~prefix:"ITERM_" k
  || String.starts_with ~prefix:"STARSHIP_" k
  || String.starts_with ~prefix:"ANTIGRAVITY_" k
  || String.starts_with ~prefix:"GEMINI_" k
  || String.starts_with ~prefix:"CLAUDE_" k
  || String.starts_with ~prefix:"OPENAI_" k
  || String.starts_with ~prefix:"SSH_" k
  || String.starts_with ~prefix:"TMUX" k
  || String.starts_with ~prefix:"XDG_SESSION_" k
  || k = "RAVEL_DRIVER_EPOCH" || k = "RAVEL_SHARED_CAS"
  || k = "RAVEL_PERMA" || k = "RAVEL_PERMA_DIR" || k = "RAVEL_REFRESH_PERMA"
  || String.starts_with ~prefix:"CAUSM_" k
  || String.starts_with ~prefix:"ANDROID_SOCKET_" k
  || String.ends_with ~suffix:"_PID" k

let is_significant_env_var k =
  if is_volatile_env_var k then false
  else
    k = "PATH" || k = "HOME" || k = "TMPDIR" || k = "TMP" || k = "TEMP"
    || k = "USER" || k = "LANG" || k = "PREFIX"
    || k = "LD_LIBRARY_PATH" || k = "LD_PRELOAD"
    || k = "CC" || k = "CXX" || k = "AR" || k = "LD" || k = "AS"
    || k = "RANLIB" || k = "NM" || k = "STRIP" || k = "OBJCOPY"
    || k = "CFLAGS" || k = "CXXFLAGS" || k = "CPPFLAGS" || k = "LDFLAGS"
    || k = "CPATH" || k = "C_INCLUDE_PATH" || k = "CPLUS_INCLUDE_PATH"
    || k = "LIBRARY_PATH" || k = "SYSROOT" || k = "SDKROOT"
    || k = "OPAM_SWITCH_PREFIX"
    || k = "XDG_CACHE_HOME" || k = "XDG_CONFIG_HOME"
    || k = "XDG_DATA_HOME" || k = "XDG_STATE_HOME"
    || String.starts_with ~prefix:"LC_" k
    || String.starts_with ~prefix:"DYLD_" k
    || String.starts_with ~prefix:"PKG_CONFIG_" k
    || String.starts_with ~prefix:"CC_" k
    || String.starts_with ~prefix:"CXX_" k
    || String.starts_with ~prefix:"AR_" k
    || String.starts_with ~prefix:"CFLAGS_" k
    || String.starts_with ~prefix:"CXXFLAGS_" k
    || String.starts_with ~prefix:"LDFLAGS_" k
    || String.starts_with ~prefix:"OCAML" k
    || String.starts_with ~prefix:"CAML" k
    || String.starts_with ~prefix:"DUNE_" k
    || String.starts_with ~prefix:"FSTAR_" k
    || String.starts_with ~prefix:"KRML_" k
    || String.starts_with ~prefix:"PULSE_" k
    || String.starts_with ~prefix:"CUSTARD_" k
    || String.starts_with ~prefix:"Z3_" k
    || String.starts_with ~prefix:"CARGO_" k
    || String.starts_with ~prefix:"RUST" k
    || String.starts_with ~prefix:"PYO3_" k
    || String.starts_with ~prefix:"ANDROID_NDK" k
    || String.starts_with ~prefix:"ANDROID_HOME" k
    || String.starts_with ~prefix:"ANDROID_SDK" k
    || String.starts_with ~prefix:"ANDROID_API" k
    || String.starts_with ~prefix:"TARGET" k
    || String.starts_with ~prefix:"PYTHON" k
    || String.starts_with ~prefix:"GO" k
    || String.starts_with ~prefix:"CGO_" k
    || String.starts_with ~prefix:"NODE_" k

let compiler_tools : string list ref = ref [
  "ocamlopt"; "ocamlc"; "ocamlfind"; "clang"; "gcc"; "cc"; "ar"; "cargo"; "rustc"
]

let register_compiler_tool name =
  if not (List.mem name !compiler_tools) then
    compiler_tools := name :: !compiler_tools

type exec_hook = {
  match_tag : string -> bool;
  on_success : state_dir:string -> shared_dir:string option -> trace:Trace.t -> exec_key:Digest.t -> stdout:string -> stderr:string -> unit;
  on_failure : state_dir:string -> cwd:string option -> since_time:float -> stdout:string -> stderr:string -> string list;
}

let exec_hooks : exec_hook list ref = ref []
let register_exec_hook h = exec_hooks := !exec_hooks @ [h]

let contains_sub s sub =
  let sl = String.length s in
  let pl = String.length sub in
  if pl = 0 then true
  else if pl > sl then false
  else
    let rec loop i =
      if i + pl > sl then false
      else if String.sub s i pl = sub then true
      else loop (i + 1)
    in
    loop 0

let is_ephemeral_path_entry dir =
  dir = ""
  || contains_sub dir "/.gemini/"
  || contains_sub dir "/.antigravity/"
  || contains_sub dir "/.claude/"
  || contains_sub dir "/.codex/"

let normalize_path_value p =
  let seen = Hashtbl.create 16 in
  String.split_on_char ':' p
  |> List.filter (fun dir ->
    if is_ephemeral_path_entry dir || Hashtbl.mem seen dir then false
    else begin
      Hashtbl.replace seen dir ();
      true
    end)
  |> String.concat ":"

let canonical_significant_env env =
  List.filter_map (fun (k, v) ->
    if not (is_significant_env_var k) then None
    else if k = "PATH" then Some (k, normalize_path_value v)
    else Some (k, v)
  ) env

let compute_exec_key (s : Effects.exec_spec) =
  let b = Digest.Builder.create "EXEC_V3" in
  let resolved = Proc.resolve_prog_in_env s.env s.prog in
  let prog_sig =
    if Sys.file_exists resolved && not (Sys.is_directory resolved) then
      Digest.to_raw_bytes (Digest.file resolved)
    else s.prog
  in
  Digest.Builder.add_str b s.prog;
  Digest.Builder.add_str b prog_sig;
  Digest.Builder.add_str_list b s.args;
  List.iter (fun arg ->
    let base = Filename.basename arg in
    if List.mem base !compiler_tools then
      let resolved_arg = Proc.resolve_prog_in_env s.env arg in
      if Sys.file_exists resolved_arg && not (Sys.is_directory resolved_arg) then begin
        Digest.Builder.add_str b base;
        Digest.Builder.add_digest b (Digest.file resolved_arg)
      end
  ) s.args;
  let clean_env = canonical_significant_env s.env in
  Digest.Builder.add_kv_sorted b clean_env;
  Digest.Builder.add_opt_str b s.cwd;
  Digest.Builder.add_opt_str b s.stdin;
  (match s.stdout_to with
  | None -> ()
  | Some p -> Digest.Builder.add_str b "STDOUT_TO"; Digest.Builder.add_str b p);
  Digest.Builder.add_int b (List.length s.inputs);
  List.iter (fun (a : Artifact.t) ->
    Digest.Builder.add_str b a.path;
    Digest.Builder.add_digest b a.content_hash
  ) s.inputs;
  Digest.Builder.add_str_list b s.outputs;
  if s.ok_codes <> [0] then begin
    Digest.Builder.add_int b (List.length s.ok_codes);
    List.iter (Digest.Builder.add_int b) s.ok_codes
  end;
  if Option.is_some s.check then Digest.Builder.add_str b "HAS_CHECK";
  Digest.Builder.finish b

type exec_fingerprint = {
  fp_exec_key : Digest.t;
  fp_prog_hash : Digest.t;
  fp_args_hash : Digest.t;
  fp_env_hash : Digest.t;
  fp_misc_hash : Digest.t;
  fp_inputs : (string * Digest.t) list;
}

let compute_exec_fingerprint (s : Effects.exec_spec) exec_key : exec_fingerprint =
  let resolved = Proc.resolve_prog_in_env s.env s.prog in
  let prog_sig =
    if Sys.file_exists resolved && not (Sys.is_directory resolved) then
      Digest.to_raw_bytes (Digest.file resolved)
    else s.prog
  in
  let b_prog = Digest.Builder.create "FP_PROG" in
  Digest.Builder.add_str b_prog s.prog;
  Digest.Builder.add_str b_prog prog_sig;
  let b_args = Digest.Builder.create "FP_ARGS" in
  Digest.Builder.add_str_list b_args s.args;
  let clean_env = canonical_significant_env s.env in
  let b_env = Digest.Builder.create "FP_ENV" in
  Digest.Builder.add_kv_sorted b_env clean_env;
  let b_misc = Digest.Builder.create "FP_MISC" in
  Digest.Builder.add_opt_str b_misc s.cwd;
  Digest.Builder.add_opt_str b_misc s.stdin;
  (match s.stdout_to with
  | None -> ()
  | Some p -> Digest.Builder.add_str b_misc "STDOUT_TO"; Digest.Builder.add_str b_misc p);
  Digest.Builder.add_str_list b_misc s.outputs;
  {
    fp_exec_key = exec_key;
    fp_prog_hash = Digest.Builder.finish b_prog;
    fp_args_hash = Digest.Builder.finish b_args;
    fp_env_hash = Digest.Builder.finish b_env;
    fp_misc_hash = Digest.Builder.finish b_misc;
    fp_inputs = List.map (fun (a : Artifact.t) -> (a.path, a.content_hash)) s.inputs;
  }

let short8 d = String.sub (Digest.to_hex d) 0 8

let explain_exec_miss prev_opt (cur : exec_fingerprint) =
  match prev_opt with
  | None -> "cold (no prior exec record for this slot)"
  | Some prev ->
    let diffs = ref [] in
    if not (Digest.equal prev.fp_prog_hash cur.fp_prog_hash) then
      diffs := "tool binary changed" :: !diffs;
    if not (Digest.equal prev.fp_args_hash cur.fp_args_hash) then
      diffs := "args changed" :: !diffs;
    if not (Digest.equal prev.fp_env_hash cur.fp_env_hash) then
      diffs := "env changed" :: !diffs;
    if not (Digest.equal prev.fp_misc_hash cur.fp_misc_hash) then
      diffs := "cwd/stdin/outputs changed" :: !diffs;
    if prev.fp_inputs <> cur.fp_inputs then begin
      let old_tbl = Hashtbl.create 16 in
      List.iter (fun (p, h) -> Hashtbl.replace old_tbl p h) prev.fp_inputs;
      let new_tbl = Hashtbl.create 16 in
      List.iter (fun (p, h) -> Hashtbl.replace new_tbl p h) cur.fp_inputs;
      let inp_diffs = ref [] in
      List.iter (fun (p, h) ->
        match Hashtbl.find_opt old_tbl p with
        | None -> inp_diffs := ("+ " ^ p) :: !inp_diffs
        | Some oh when not (Digest.equal oh h) ->
          inp_diffs := (Printf.sprintf "%s (%s -> %s)" p (short8 oh) (short8 h)) :: !inp_diffs
        | Some _ -> ()
      ) cur.fp_inputs;
      List.iter (fun (p, _) ->
        if not (Hashtbl.mem new_tbl p) then inp_diffs := ("- " ^ p) :: !inp_diffs
      ) prev.fp_inputs;
      let msg =
        match List.rev !inp_diffs with
        | [] -> "input ordering changed"
        | xs ->
          let shown =
            if List.length xs <= 3 then xs
            else [List.nth xs 0; List.nth xs 1; Printf.sprintf "... (+%d more)" (List.length xs - 2)]
          in
          "inputs: " ^ String.concat ", " shown
      in
      diffs := msg :: !diffs
    end;
    match List.rev !diffs with
    | [] -> "forced or uncached"
    | xs -> String.concat "; " xs

let load_exec_fps state_dir =
  let tbl : (string * string, exec_fingerprint) Hashtbl.t = Hashtbl.create 64 in
  let path = Filename.concat state_dir "exec_fp.bin" in
  (if Sys.file_exists path then
    try
      let data = In_channel.with_open_bin path In_channel.input_all in
      let len = String.length data in
      if len >= 10 && String.sub data 0 4 = "RVFP" then begin
        let b = Bytes.unsafe_of_string data in
        if Bytes.get_uint16_le b 4 = 1 then begin
          let pos = ref 6 in
          let get_u32 () =
            if !pos + 4 > len then failwith "eof";
            let v = Int32.to_int (Bytes.get_int32_le b !pos) in
            pos := !pos + 4;
            v
          in
          let get_str () =
            let n = get_u32 () in
            if n < 0 || !pos + n > len then failwith "str";
            let out = String.sub data !pos n in
            pos := !pos + n;
            out
          in
          let get_dig () =
            if !pos + 32 > len then failwith "dig";
            let out = Digest.of_raw_bytes (String.sub data !pos 32) in
            pos := !pos + 32;
            out
          in
          let count = get_u32 () in
          for _ = 1 to count do
            let tag = get_str () in
            let out_k = get_str () in
            let fp_exec_key = get_dig () in
            let fp_prog_hash = get_dig () in
            let fp_args_hash = get_dig () in
            let fp_env_hash = get_dig () in
            let fp_misc_hash = get_dig () in
            let ni = get_u32 () in
            let fp_inputs = List.init ni (fun _ -> let p = get_str () in let h = get_dig () in (p, h)) in
            Hashtbl.replace tbl (tag, out_k) {
              fp_exec_key; fp_prog_hash; fp_args_hash; fp_env_hash; fp_misc_hash; fp_inputs
            }
          done
        end
      end
    with _ -> ());
  tbl

let save_exec_fps state_dir tbl =
  let path = Filename.concat state_dir "exec_fp.bin" in
  let tmp = path ^ Printf.sprintf ".tmp.%d" (Unix.getpid ()) in
  let buf = Buffer.create 1024 in
  let add_u16 n = let b = Bytes.create 2 in Bytes.set_uint16_le b 0 n; Buffer.add_bytes buf b in
  let add_u32 n = let b = Bytes.create 4 in Bytes.set_int32_le b 0 (Int32.of_int n); Buffer.add_bytes buf b in
  let add_str x = add_u32 (String.length x); Buffer.add_string buf x in
  let add_dig d = Buffer.add_string buf (Digest.to_raw_bytes d) in
  Buffer.add_string buf "RVFP";
  add_u16 1;
  add_u32 (Hashtbl.length tbl);
  Hashtbl.iter (fun (tag, out_k) fp ->
    add_str tag;
    add_str out_k;
    add_dig fp.fp_exec_key;
    add_dig fp.fp_prog_hash;
    add_dig fp.fp_args_hash;
    add_dig fp.fp_env_hash;
    add_dig fp.fp_misc_hash;
    add_u32 (List.length fp.fp_inputs);
    List.iter (fun (p, h) -> add_str p; add_dig h) fp.fp_inputs
  ) tbl;
  Out_channel.with_open_bin tmp (fun oc -> output_string oc (Buffer.contents buf));
  Unix.rename tmp path

let ensure_parent_dirs path =
  let rec mkdir_p dir =
    if dir = "" || dir = "." || dir = "/" then ()
    else if Sys.file_exists dir then ()
    else begin
      mkdir_p (Filename.dirname dir);
      try Unix.mkdir dir 0o755 with Unix.Unix_error (Unix.EEXIST, _, _) -> ()
    end
  in
  mkdir_p (Filename.dirname path)

let rec unlink_ro_hardlinks_in_dir dir =
  try
    Array.iter (fun name ->
      let full = Filename.concat dir name in
      try
        let st = Unix.lstat full in
        match st.Unix.st_kind with
        | Unix.S_DIR -> unlink_ro_hardlinks_in_dir full
        | Unix.S_REG when st.Unix.st_nlink > 1 && (st.Unix.st_perm land 0o222) = 0 ->
          (try Unix.unlink full with Unix.Unix_error _ -> ())
        | _ -> ()
      with Unix.Unix_error _ -> ()
    ) (Sys.readdir dir)
  with _ -> ()

let unlink_if_file path =
  match Unix.lstat path with
  | exception Unix.Unix_error _ -> ()
  | { Unix.st_kind = Unix.S_DIR; _ } -> unlink_ro_hardlinks_in_dir path
  | _ -> (try Unix.unlink path with Unix.Unix_error _ -> ())

let apply_filter_opt fn_opt text =
  match fn_opt with
  | None -> text
  | Some fn ->
    if text = "" then ""
    else
      let lines = String.split_on_char '\n' text in
      let lines =
        match List.rev lines with
        | "" :: rest -> List.rev rest
        | _ -> lines
      in
      match List.filter_map fn lines with
      | [] -> ""
      | kept -> String.concat "\n" kept ^ "\n"

let run ?(config = default_config ()) ?(shared_dir = Trace.shared_dir ()) ?(force_tags = []) ?(force = false) ?(force_targets = []) ?on_event ?(should_abort = fun () -> false) reg root_key =
  Digest.with_stat_cache ~state_dir:config.state_dir (fun () ->
  let run_t0 = Unix.gettimeofday () in
  let flight_lines : string list ref = ref [] in
  let trace_log kind key detail =
    let dt_ms = int_of_float ((Unix.gettimeofday () -. run_t0) *. 1000.0) in
    let line = Printf.sprintf "[+%6dms] %-11s %-32s | %s" dt_ms kind key detail in
    flight_lines := line :: !flight_lines;
    match on_event with
    | Some f -> f (Trace_event { kind; key; detail })
    | None -> ()
  in
  let emit ev =
    match on_event with
    | Some f -> f ev
    | None ->
      (match ev with
      | Exec_output { stdout; stderr; _ } ->
        if stdout <> "" then (output_string Stdlib.stdout stdout; flush Stdlib.stdout);
        if stderr <> "" then (output_string Stdlib.stderr stderr; flush Stdlib.stderr)
      | _ -> ())
  in

  Sys.catch_break true;
  let prev_sigterm =
    try Some (Sys.signal Sys.sigterm (Sys.Signal_handle (fun _ -> raise Sys.Break)))
    with _ -> None
  in
  let restore_signals () =
    match prev_sigterm with
    | Some old -> (try Sys.set_signal Sys.sigterm old with _ -> ())
    | None -> ()
  in

  let cas = Cas.create config.state_dir in
  let shared_cas_opt = Option.map (fun d -> (d, Cas.create d)) shared_dir in
  let trace = Trace.open_store config.state_dir in
  let exe_epoch =
    match Sys.getenv_opt "RAVEL_DRIVER_EPOCH" with
    | Some e when e <> "" -> e
    | _ ->
      (try Digest.to_hex (Digest.file Sys.executable_name)
      with _ -> "unknown")
  in
  Trace.sync_rules_epoch trace exe_epoch;
  let blevel_tbl = Trace.compute_blevels trace in

  let contains_sub s sub =
    let slen = String.length s in
    let sublen = String.length sub in
    if sublen = 0 then true
    else if sublen > slen then false
    else
      let rec loop i =
        if i + sublen > slen then false
        else if String.sub s i sublen = sub then true
        else loop (i + 1)
      in
      loop 0
  in
  let is_forced_key k =
    if force_targets <> [] then
      List.exists (fun target ->
        k = target
        || String.starts_with ~prefix:"__cli_" k
        || (String.contains target ':' &&
            let colon = String.index target ':' in
            let suffix = String.sub target (colon + 1) (String.length target - colon - 1) in
            suffix <> "" && contains_sub k suffix)
      ) force_targets
    else if force then
      k = root_key || String.starts_with ~prefix:"__cli_" k
    else false
  in

  let memo : (string, node_state) Hashtbl.t = Hashtbl.create 64 in
  let deps_by_rule : (string, Trace.dep_obs list) Hashtbl.t = Hashtbl.create 64 in
  let oracle_cache : (string * Digest.t, string * Digest.t) Hashtbl.t = Hashtbl.create 32 in
  let ready : (unit -> unit) Queue.t = Queue.create () in
  let pending_execs : pending_exec list ref = ref [] in
  let active_procs : active_proc list ref = ref [] in
  let cache_hits = ref 0 in
  let execs_run = ref 0 in
  let exec_fps = load_exec_fps config.state_dir in
  let claimed_exec_outputs : (string, string) Hashtbl.t = Hashtbl.create 64 in
  let claim_exec_outputs ~owner outputs =
    List.iter (fun out_p ->
      match Hashtbl.find_opt claimed_exec_outputs out_p with
      | Some prev_owner ->
        trace_log "CONFLICT" out_p (Printf.sprintf "overlapping exec outputs: %s vs %s" prev_owner owner);
        raise (Write_conflict {
          path = out_p;
          prev_owner;
          prev_hash = Digest.string prev_owner;
          new_owner = owner;
          new_hash = Digest.string owner;
        })
      | None ->
        Hashtbl.replace claimed_exec_outputs out_p owner
    ) outputs
  in
  let written_paths : (string, string * Digest.t) Hashtbl.t = Hashtbl.create 64 in
  let check_and_record_write ~owner (a : Artifact.t) =
    if a.kind <> Artifact.Virtual then begin
      match Hashtbl.find_opt written_paths a.path with
      | Some (prev_owner, prev_hash) when not (Digest.equal prev_hash a.content_hash) ->
        trace_log "CONFLICT" a.path
          (Printf.sprintf "%s (%s) vs %s (%s)" prev_owner (short8 prev_hash) owner (short8 a.content_hash));
        raise (Write_conflict {
          path = a.path;
          prev_owner;
          prev_hash;
          new_owner = owner;
          new_hash = a.content_hash;
        })
      | _ ->
        Hashtbl.replace written_paths a.path (owner, a.content_hash)
    end
  in

  let enqueue f = Queue.add f ready in

  let rec run_with_handler :
      'r.
      stack:string list ->
      obs_ref:Trace.dep_obs list ref ->
      rule_execs:int ref ->
      rule_key:string ->
      (unit -> 'r) ->
      ('r -> unit) ->
      (exn -> unit) ->
      unit =
   fun (type r) ~stack ~obs_ref ~rule_execs ~rule_key (fn : unit -> r) (on_ok : r -> unit) (on_err : exn -> unit) ->
    match_with fn ()
      {
        retc = on_ok;
        exnc = on_err;
        effc =
          (fun (type a) (eff : a Effect.t) ->
            match eff with
            | Effects.Need req_key ->
              Some
                (fun (k : (a, unit) continuation) ->
                  handle_need ~cutoff:false ~stack ~obs_ref ~caller_rule:rule_key req_key k)
            | Effects.Need_cutoff req_key ->
              Some
                (fun (k : (a, unit) continuation) ->
                  handle_need ~cutoff:true ~stack ~obs_ref ~caller_rule:rule_key req_key k)
            | Effects.Read_file path ->
              Some
                (fun (k : (a, unit) continuation) ->
                  match In_channel.with_open_bin path In_channel.input_all with
                  | content ->
                    let h = Digest.string content in
                    obs_ref := Trace.Obs_file_read { path; hash = h } :: !obs_ref;
                    enqueue (fun () -> continue k content)
                  | exception exn ->
                    enqueue (fun () -> discontinue k exn))
            | Effects.Oracle { id; input; persist; fn = ofn } ->
              Some
                (fun (k : (a, unit) continuation) ->
                  let in_h = Digest.string input in
                  let out, out_h =
                    match Hashtbl.find_opt oracle_cache (id, in_h) with
                    | Some cached -> cached
                    | None ->
                      (match if persist then Trace.find_oracle trace id in_h else None with
                      | Some o ->
                        Hashtbl.replace oracle_cache (id, in_h) (o.output, o.output_hash);
                        (o.output, o.output_hash)
                      | None ->
                        let res = ofn () in
                        let h = Digest.string res in
                        Hashtbl.replace oracle_cache (id, in_h) (res, h);
                        if persist then
                          Trace.record_oracle trace { id; input_hash = in_h; output = res; output_hash = h };
                        (res, h))
                  in
                  obs_ref := Trace.Obs_oracle { id; input_hash = in_h; output_hash = out_h } :: !obs_ref;
                  enqueue (fun () -> continue k out))
            | Effects.Exec spec ->
              Some
                (fun (k : (a, unit) continuation) ->
                  let exec_key = compute_exec_key spec in
                  let force_this = is_forced_key rule_key || List.mem spec.tag force_tags in
                  let local_hit =
                    if force_this then None else
                    (match Trace.find_exec trace exec_key with
                    | Some ex when List.for_all (Cas.has_artifact cas) ex.outputs -> Some ex
                    | _ -> None)
                  in
                  let shared_hit =
                    if force_this then None else
                    match local_hit, shared_cas_opt with
                    | Some _, _ -> None
                    | None, None -> None
                    | None, Some (sdir, scas) ->
                      (match Trace.shared_find_exec sdir scas exec_key with
                      | None -> None
                      | Some ex ->
                        try
                          List.iter (Cas.import_artifact ~src_cas:scas ~dst_cas:cas) ex.outputs;
                          Trace.record_exec trace ex;
                          Trace.record_queries trace exec_key (Trace.shared_find_queries sdir exec_key);
                          Some ex
                        with _ -> None)
                  in
                  let fmt_outs =
                    match spec.outputs with
                    | [] -> "<exec>"
                    | [p] -> Filename.basename p
                    | p :: rest -> Printf.sprintf "%s (+%d)" (Filename.basename p) (List.length rest)
                  in
                  let slot_k = (spec.tag, String.concat "\000" spec.outputs) in
                  let cur_fp = compute_exec_fingerprint spec exec_key in
                  match (match local_hit with Some _ -> local_hit | None -> shared_hit) with
                  | Some ex ->
                    (try
                      let owner = "exec-hit:" ^ spec.tag ^ ":" ^ rule_key in
                      claim_exec_outputs ~owner spec.outputs;
                      List.iter (fun (a : Artifact.t) ->
                        check_and_record_write ~owner a;
                        Cas.materialize_artifact cas a;
                        trace_log "MAT" a.path (short8 a.content_hash ^ " (" ^ owner ^ ")")
                      ) ex.outputs;
                      Hashtbl.replace exec_fps slot_k cur_fp;
                      trace_log "EXEC-HIT" (spec.tag ^ ":" ^ fmt_outs)
                        ((if Option.is_some local_hit then "local CAS" else "shared CAS")
                         ^ " key=" ^ short8 exec_key);
                      incr cache_hits;
                      emit (Exec_cached { tag = spec.tag; outputs = spec.outputs });
                      let resolved_p = Proc.resolve_prog_in_env spec.env spec.prog in
                      (if Sys.file_exists resolved_p && not (Sys.is_directory resolved_p) then
                        obs_ref := Trace.Obs_file_read { path = resolved_p; hash = Digest.file resolved_p } :: !obs_ref);
                      obs_ref :=
                        Trace.Obs_exec
                          { exec_key; peak_rss_kb = ex.peak_rss_kb; duration_ms = ex.duration_ms }
                        :: !obs_ref;
                      enqueue (fun () -> continue k ex.outputs)
                    with exn ->
                      enqueue (fun () -> discontinue k exn))
                  | None ->
                    let miss_reason = explain_exec_miss (Hashtbl.find_opt exec_fps slot_k) cur_fp in
                    trace_log "EXEC-MISS" (spec.tag ^ ":" ^ fmt_outs)
                      (miss_reason ^ " [key=" ^ short8 exec_key ^ "]");
                    let hist =
                      match Trace.find_slot_rss trace ~tag:spec.tag ~outputs:spec.outputs with
                      | Some r -> r
                      | None -> Trace.median_rss_for_tag trace spec.tag
                    in
                    let hint = Option.value spec.mem_hint_kb ~default:config.mem.default_mem_kb in
                    let predicted_kb = max hist hint in
                    let slot_ms = Trace.find_slot_ms trace ~tag:spec.tag ~outputs:spec.outputs in
                    incr rule_execs;
                    pending_execs :=
                      { spec; exec_key; rule_key; predicted_kb; slot_ms; obs_ref; k } :: !pending_execs)
            | Effects.Par thunks ->
              Some
                (fun (k : (a, unit) continuation) ->
                  let n = List.length thunks in
                  if n = 0 then enqueue (fun () -> continue k [])
                  else begin
                    let results = Array.make n None in
                    let rem = ref n in
                    let settled = ref false in
                    List.iteri
                      (fun i thunk ->
                        enqueue (fun () ->
                          run_with_handler ~stack ~obs_ref ~rule_execs ~rule_key thunk
                            (fun v ->
                              if not !settled then begin
                                results.(i) <- Some v;
                                decr rem;
                                if !rem = 0 then begin
                                  settled := true;
                                  let out = Array.to_list (Array.map Option.get results) in
                                  enqueue (fun () -> continue k out)
                                end
                              end)
                            (fun exn ->
                              if not !settled then begin
                                settled := true;
                                enqueue (fun () -> discontinue k exn)
                              end)))
                      thunks
                  end)
            | _ -> None);
      }

  and handle_need ~cutoff ~stack ~obs_ref ~caller_rule req_key (k : (Artifact.t, unit) continuation) =
    if List.mem req_key stack then
      enqueue (fun () -> discontinue k (Cyclic_dependency (List.rev (req_key :: stack))))
    else
      let record_and_resume art =
        let obs =
          if cutoff then Trace.Obs_need_cutoff { key = req_key; hash = Artifact.effective_hash art }
          else Trace.Obs_need { key = req_key; hash = art.content_hash }
        in
        obs_ref := obs :: !obs_ref;
        enqueue (fun () -> continue k art)
      in
      match Hashtbl.find_opt memo req_key with
      | Some (Done art) -> record_and_resume art
      | Some (Failed exn) -> enqueue (fun () -> discontinue k exn)
      | Some (Running waiters) ->
        waiters := { caller_rule; caller_obs = obs_ref; cutoff; req_key; k } :: !waiters
      | None ->
        let waiters = ref [ { caller_rule; caller_obs = obs_ref; cutoff; req_key; k } ] in
        Hashtbl.replace memo req_key (Running waiters);
        enqueue (fun () -> start_rule ~stack:(req_key :: stack) req_key waiters)

  and artifact_exists_on_disk (a : Artifact.t) =
    match a.kind with
    | Artifact.Virtual -> true
    | Artifact.File -> Sys.file_exists a.path && not (Sys.is_directory a.path)
    | Artifact.Dir_tree -> Sys.file_exists a.path && Sys.is_directory a.path

  and validate_trace_deps ~stack (r : Trace.rule_record) : string option =
    if not (Cas.has_artifact cas r.result) then Some ("result missing from CAS: " ^ r.result.path)
    else if not (artifact_exists_on_disk r.result) then Some ("result missing on disk: " ^ r.result.path)
    else
      let rec check = function
        | [] -> None
        | dep :: rest ->
          let fail_opt =
            match dep with
            | Trace.Obs_file_read { path; hash } ->
              if Sys.file_exists path && not (Sys.is_directory path) && Digest.equal (Digest.file path) hash then None
              else Some ("file changed: " ^ path)
            | Trace.Obs_need { key; hash } ->
              let art = Effects.need key in
              if artifact_exists_on_disk art && Digest.equal art.content_hash hash then None
              else Some (Printf.sprintf "dep changed: %s (%s -> %s)" key (short8 hash) (short8 art.content_hash))
            | Trace.Obs_need_cutoff { key; hash } ->
              let art = Effects.need_cutoff key in
              if not (Digest.equal (Artifact.effective_hash art) hash) then
                Some (Printf.sprintf "cutoff changed: %s (%s -> %s)" key (short8 hash) (short8 (Artifact.effective_hash art)))
              else if not (r.result.kind = Artifact.Virtual
                           || r.result.path <> art.path
                           || Digest.equal r.result.content_hash art.content_hash) then
                Some (Printf.sprintf "alias content changed: %s (%s -> %s)" key (short8 r.result.content_hash) (short8 art.content_hash))
              else begin
                if not (Digest.equal art.content_hash hash) && Option.is_some art.cutoff_hash then
                  trace_log "CUTOFF" r.rule_key (Printf.sprintf "skipped rebuild via %s (cutoff=%s)" key (short8 hash));
                None
              end
            | Trace.Obs_oracle { id; input_hash; output_hash } ->
              (match Hashtbl.find_opt oracle_cache (id, input_hash) with
              | Some (_, out_h) when Digest.equal out_h output_hash -> None
              | Some _ -> Some ("oracle output changed: " ^ id)
              | None ->
                (match Trace.find_oracle trace id input_hash with
                | Some o when Digest.equal o.output_hash output_hash ->
                  Hashtbl.replace oracle_cache (id, input_hash) (o.output, o.output_hash);
                  None
                | _ -> Some ("oracle invalidated: " ^ id)))
            | Trace.Obs_exec { exec_key; _ } ->
              (match Trace.find_exec trace exec_key with
              | Some ex when List.for_all (fun (a : Artifact.t) -> Cas.has_artifact cas a && artifact_exists_on_disk a) ex.outputs -> None
              | _ -> Some ("exec outputs missing: " ^ short8 exec_key))
          in
          (match fail_opt with Some _ as why -> why | None -> check rest)
      in
      let _ = stack in
      check r.deps

  and start_rule ~stack key waiters =
    let finish_ok ~from_cache ~rule_execs_count ~peak_rss_kb ~duration_ms obs_list art =
      Hashtbl.replace memo key (Done art);
      Hashtbl.replace deps_by_rule key obs_list;
      let is_ephemeral = String.starts_with ~prefix:"__cli_" key in
      if from_cache then begin
        incr cache_hits;
        emit (Rule_cached key)
      end else if not is_ephemeral then
        Trace.record_rule trace
          { rule_key = key; deps = obs_list; result = art; peak_rss_kb; duration_ms };
      emit (Rule_done { key; cached = (from_cache || rule_execs_count = 0); duration_ms });
      List.iter
        (fun (w : waiter) ->
          let obs =
            if w.cutoff then Trace.Obs_need_cutoff { key = w.req_key; hash = Artifact.effective_hash art }
            else Trace.Obs_need { key = w.req_key; hash = art.content_hash }
          in
          w.caller_obs := obs :: !(w.caller_obs);
          enqueue (fun () -> continue w.k art))
        (List.rev !waiters)
    in
    let finish_err exn =
      Hashtbl.replace memo key (Failed exn);
      List.iter (fun (w : waiter) -> enqueue (fun () -> discontinue w.k exn)) (List.rev !waiters)
    in
    let run_fresh () =
      let t0 = Unix.gettimeofday () in
      let obs_ref = ref [] in
      let rule_execs = ref 0 in
      match resolve_rule reg key with
      | exception exn -> finish_err exn
      | fn ->
        run_with_handler ~stack ~obs_ref ~rule_execs ~rule_key:key fn
          (fun art ->
            try
              Cas.store_artifact cas art;
              let obs_list = List.rev !obs_ref in
              let dt_ms = int_of_float ((Unix.gettimeofday () -. t0) *. 1000.0) in
              let max_rss =
                List.fold_left
                  (fun acc -> function
                    | Trace.Obs_exec { peak_rss_kb; _ } -> max acc peak_rss_kb
                    | _ -> acc)
                  0 obs_list
              in
              finish_ok ~from_cache:false ~rule_execs_count:!rule_execs ~peak_rss_kb:max_rss ~duration_ms:dt_ms obs_list art
            with exn -> finish_err exn)
          finish_err
    in
    let force_rule =
      is_forced_key key
      || (force_tags <> [] && (String.starts_with ~prefix:"test:" key || key = "test" || key = "tests"))
    in
    let stale_rule = Trace.is_rule_stale trace key in
    match (if force_rule || stale_rule || String.starts_with ~prefix:"__cli_" key then None else Trace.find_rule trace key) with
    | None ->
      trace_log "RULE-MISS" key (if stale_rule then "manifest changed (stale epoch)" else "no trace record");
      run_fresh ()
    | Some cached_rec ->
      let val_obs_ref = ref [] in
      let val_execs = ref 0 in
      run_with_handler ~stack ~obs_ref:val_obs_ref ~rule_execs:val_execs ~rule_key:key
        (fun () -> validate_trace_deps ~stack cached_rec)
        (function
          | None ->
            let owner = "rule-hit:" ^ key in
            check_and_record_write ~owner cached_rec.result;
            (try
              Cas.materialize_artifact cas cached_rec.result;
              if cached_rec.result.kind <> Artifact.Virtual then
                trace_log "MAT" cached_rec.result.path (short8 cached_rec.result.content_hash ^ " (" ^ owner ^ ")");
              trace_log "RULE-HIT" key "all trace deps valid";
              finish_ok ~from_cache:true ~rule_execs_count:0
                ~peak_rss_kb:cached_rec.peak_rss_kb
                ~duration_ms:cached_rec.duration_ms
                cached_rec.deps cached_rec.result
            with exn ->
              (match exn with Write_conflict _ -> finish_err exn | _ -> run_fresh ()))
          | Some why ->
            trace_log "RULE-MISS" key why;
            run_fresh ())
        (fun _ -> run_fresh ())
  in

  let dispatch_pending_execs () =
    if !pending_execs <> [] then begin
      let waiter_memo = Hashtbl.create 32 in
      let rec count_waiters seen key =
        if Hashtbl.mem seen key then 0
        else begin
          Hashtbl.replace seen key ();
          match Hashtbl.find_opt waiter_memo key with
          | Some v -> v
          | None ->
            let direct =
              match Hashtbl.find_opt memo key with
              | Some (Running ws) -> !ws
              | _ -> []
            in
            let total =
              List.fold_left (fun acc (w : waiter) ->
                if w.caller_rule = "" || w.caller_rule = key then acc
                else acc + 1 + count_waiters seen w.caller_rule
              ) 0 direct
            in
            Hashtbl.replace waiter_memo key total;
            total
        end
      in
      let prio_of (pe : pending_exec) =
        let bl = Option.value (Hashtbl.find_opt blevel_tbl pe.rule_key) ~default:0 in
        let live_w = count_waiters (Hashtbl.create 16) pe.rule_key in
        (bl, live_w, pe.slot_ms, -pe.predicted_kb)
      in
      let sorted =
        List.sort (fun a b -> compare (prio_of b) (prio_of a)) !pending_execs
      in
      let remaining = ref [] in
      let running_count = ref (List.length !active_procs) in
      let running_mem =
        ref (List.fold_left (fun acc (ap : active_proc) -> acc + ap.predicted_kb) 0 !active_procs)
      in
      let running_by_tag : (string, int) Hashtbl.t = Hashtbl.create 8 in
      List.iter (fun (ap : active_proc) ->
        let c = Option.value (Hashtbl.find_opt running_by_tag ap.spec.tag) ~default:0 in
        Hashtbl.replace running_by_tag ap.spec.tag (c + 1)
      ) !active_procs;
      List.iter
        (fun (pe : pending_exec) ->
          let tag_ok =
            match Hashtbl.find_opt reg.tag_limits pe.spec.tag with
            | None -> true
            | Some max_n ->
              let cur = Option.value (Hashtbl.find_opt running_by_tag pe.spec.tag) ~default:0 in
              cur < max_n
          in
          if tag_ok && Mem.can_dispatch config.mem
               ~running_count:!running_count
               ~running_mem_kb:!running_mem
               ~predicted_kb:pe.predicted_kb
          then begin
            try
              let disp_owner = "exec-run:" ^ pe.spec.tag ^ ":" ^ pe.rule_key in
              claim_exec_outputs ~owner:disp_owner pe.spec.outputs;
              List.iter ensure_parent_dirs pe.spec.outputs;
              List.iter unlink_if_file pe.spec.outputs;
              let handle =
                Proc.spawn ~prog:pe.spec.prog ~args:pe.spec.args ~env:pe.spec.env
                  ?cwd:pe.spec.cwd ?stdin:pe.spec.stdin ()
              in
              incr execs_run;
              incr running_count;
              let cur_t = Option.value (Hashtbl.find_opt running_by_tag pe.spec.tag) ~default:0 in
              Hashtbl.replace running_by_tag pe.spec.tag (cur_t + 1);
              running_mem := !running_mem + pe.predicted_kb;
              emit (Exec_started {
                tag = pe.spec.tag;
                prog = pe.spec.prog;
                outputs = pe.spec.outputs;
                predicted_kb = pe.predicted_kb;
              });
              active_procs :=
                {
                  handle;
                  spec = pe.spec;
                  exec_key = pe.exec_key;
                  predicted_kb = pe.predicted_kb;
                  start_time = Unix.gettimeofday ();
                  obs_ref = pe.obs_ref;
                  k = pe.k;
                }
                :: !active_procs
            with exn ->
              enqueue (fun () -> discontinue pe.k exn)
          end else
            remaining := pe :: !remaining)
        sorted;
      pending_execs := List.rev !remaining
    end
  in

  let poll_active_procs () =
    let still_running = ref [] in
    List.iter
      (fun (ap : active_proc) ->
        let new_out, new_err = Proc.read_new_output ap.handle in
        let stream_out = if Option.is_some ap.spec.stdout_to then "" else new_out in
        if stream_out <> "" || new_err <> "" then begin
          let out_f = apply_filter_opt ap.spec.filter_out stream_out in
          let err_f = apply_filter_opt ap.spec.filter_out new_err in
          if out_f <> "" || err_f <> "" then
            emit (Exec_output { tag = ap.spec.tag; outputs = ap.spec.outputs; stdout = out_f; stderr = err_f })
        end;
        match Proc.poll ap.handle with
        | None -> still_running := ap :: !still_running
        | Some (Proc.Exited { code; peak_rss_kb; stdout; stderr; _ }) ->
          let check_res =
            match ap.spec.check with
            | Some check_fn ->
              let out_f = apply_filter_opt ap.spec.filter_out stdout in
              let err_f = apply_filter_opt ap.spec.filter_out stderr in
              (try check_fn ~code ~stdout:out_f ~stderr:err_f
               with exn -> Error (Printexc.to_string exn))
            | None ->
              if List.mem code ap.spec.ok_codes then Ok () else Error ""
          in
          (match check_res with
          | Ok () ->
            let fin_out, fin_err = Proc.read_new_output ap.handle in
            let stream_out = if Option.is_some ap.spec.stdout_to then "" else fin_out in
            if stream_out <> "" || fin_err <> "" then begin
              let out_f = apply_filter_opt ap.spec.filter_out stream_out in
              let err_f = apply_filter_opt ap.spec.filter_out fin_err in
              if out_f <> "" || err_f <> "" then
                emit (Exec_output { tag = ap.spec.tag; outputs = ap.spec.outputs; stdout = out_f; stderr = err_f })
            end;
            let dt_ms = int_of_float ((Unix.gettimeofday () -. ap.start_time) *. 1000.0) in
            emit (Exec_finished {
              tag = ap.spec.tag;
              prog = ap.spec.prog;
              outputs = ap.spec.outputs;
              duration_ms = dt_ms;
              peak_rss_kb;
            });
            (try
              (match ap.spec.stdout_to with
              | None -> ()
              | Some out_p ->
                ensure_parent_dirs out_p;
                let tmp = out_p ^ Printf.sprintf ".tmp.%d" (Unix.getpid ()) in
                (try
                  Out_channel.with_open_bin tmp (fun oc -> output_string oc stdout);
                  Unix.rename tmp out_p
                 with exn ->
                  (try Unix.unlink tmp with Unix.Unix_error _ -> ());
                  raise exn));
              let arts = List.map Artifact.of_path ap.spec.outputs in
              let cutoff =
                match ap.spec.cutoff_fn with
                | None -> None
                | Some f -> f arts
              in
              let arts = List.map (fun (a : Artifact.t) -> { a with cutoff_hash = cutoff }) arts in
              let owner = "exec-run:" ^ ap.spec.tag ^ ":" ^ short8 ap.exec_key in
              List.iter (fun (a : Artifact.t) ->
                check_and_record_write ~owner a;
                Cas.store_artifact cas a;
                trace_log "PROD" a.path (short8 a.content_hash ^ " (" ^ owner ^ ")")
              ) arts;
              let slot_k = (ap.spec.tag, String.concat "\000" ap.spec.outputs) in
              Hashtbl.replace exec_fps slot_k (compute_exec_fingerprint ap.spec ap.exec_key);
              let ex_rec : Trace.exec_record = {
                exec_key = ap.exec_key;
                tag = ap.spec.tag;
                outputs = arts;
                peak_rss_kb;
                duration_ms = dt_ms;
              } in
              Trace.record_exec trace ex_rec;
              List.iter (fun (hk : exec_hook) ->
                if hk.match_tag ap.spec.tag then
                  hk.on_success ~state_dir:config.state_dir ~shared_dir ~trace ~exec_key:ap.exec_key ~stdout ~stderr
              ) !exec_hooks;
              (match shared_cas_opt with
              | Some (sdir, _) -> Trace.shared_store_exec sdir ~local_cas:cas ex_rec
              | None -> ());
              let resolved_p = Proc.resolve_prog_in_env ap.spec.env ap.spec.prog in
              (if Sys.file_exists resolved_p && not (Sys.is_directory resolved_p) then
                ap.obs_ref := Trace.Obs_file_read { path = resolved_p; hash = Digest.file resolved_p } :: !(ap.obs_ref));
              ap.obs_ref :=
                Trace.Obs_exec { exec_key = ap.exec_key; peak_rss_kb; duration_ms = dt_ms }
                :: !(ap.obs_ref);
              enqueue (fun () -> continue ap.k arts)
            with exn ->
              enqueue (fun () -> discontinue ap.k exn))
          | Error check_err ->
            Trace.prune_unreferenced_execs trace ~keep_exec_keys:(
              List.filter (fun k -> not (Digest.equal k ap.exec_key))
                (List.map (fun (e : Trace.exec_record) -> e.exec_key) (Trace.all_execs trace))
            );
            let stderr = apply_filter_opt ap.spec.filter_out stderr in
            let stdout = apply_filter_opt ap.spec.filter_out stdout in
            let smt2_notes =
              List.concat_map (fun (hk : exec_hook) ->
                if hk.match_tag ap.spec.tag then
                  hk.on_failure ~state_dir:config.state_dir ~cwd:ap.spec.cwd ~since_time:ap.start_time ~stdout ~stderr
                else []
              ) !exec_hooks
            in
            let combined_err =
              let base =
                match stdout, stderr with
                | "", s | s, "" -> s
                | o, e -> o ^ "\n" ^ e
              in
              let base =
                if check_err = "" then base
                else if base = "" then check_err
                else check_err ^ "\n" ^ base
              in
              if smt2_notes = [] then base
              else base ^ "\n" ^ String.concat "\n" smt2_notes
            in
            emit (Exec_failed_ev { tag = ap.spec.tag; prog = ap.spec.prog; code });
            let exn = Exec_failed { prog = ap.spec.prog; args = ap.spec.args; code; stderr = combined_err } in
            enqueue (fun () -> discontinue ap.k exn))
        | Some (Proc.Signaled { signal; stderr; _ }) ->
          let stderr = apply_filter_opt ap.spec.filter_out stderr in
          emit (Exec_failed_ev { tag = ap.spec.tag; prog = ap.spec.prog; code = 128 + signal });
          let exn = Exec_signaled { prog = ap.spec.prog; signal; stderr } in
          enqueue (fun () -> discontinue ap.k exn))
      (List.rev !active_procs);
    active_procs := !still_running
  in

  let root_waiters = ref [] in
  Hashtbl.replace memo root_key (Running root_waiters);
  enqueue (fun () -> start_rule ~stack:[root_key] root_key root_waiters);

  let flush_flight_state () =
    (try save_exec_fps config.state_dir exec_fps with _ -> ());
    (try
      let fp_path = Filename.concat config.state_dir "flight.log" in
      ensure_parent_dirs fp_path;
      let tmp = fp_path ^ Printf.sprintf ".tmp.%d" (Unix.getpid ()) in
      Out_channel.with_open_bin tmp (fun oc ->
        List.iter (fun l -> output_string oc l; output_char oc '\n') (List.rev !flight_lines));
      Unix.rename tmp fp_path
    with _ -> ())
  in
  let cleanup_and_raise exn =
    Proc.kill_all_active ();
    flush_flight_state ();
    (try Trace.close trace with _ -> ());
    restore_signals ();
    raise exn
  in

  let last_tick = ref 0.0 in
  let last_abort_check = ref 0.0 in
  (try
    while
      not (Queue.is_empty ready) || !pending_execs <> [] || !active_procs <> []
    do
      let now0 = Unix.gettimeofday () in
      if now0 -. !last_abort_check >= 0.10 then begin
        last_abort_check := now0;
        if should_abort () then raise Build_aborted
      end;
      while not (Queue.is_empty ready) do
        let task = Queue.take ready in
        task ()
      done;
      dispatch_pending_execs ();
      if !active_procs <> [] then begin
        poll_active_procs ();
        dispatch_pending_execs ();
        let now = Unix.gettimeofday () in
        if now -. !last_tick >= 0.10 then begin
          last_tick := now;
          if should_abort () then raise Build_aborted;
          let running =
            List.map (fun (ap : active_proc) ->
              (ap.spec.tag, ap.spec.outputs, now -. ap.start_time)
            ) !active_procs
          in
          emit (Tick {
            running;
            queued = List.length !pending_execs;
            mem_avail_kb = config.mem.avail_kb_fn ();
          })
        end;
        if Queue.is_empty ready && !active_procs <> [] then Unix.sleepf 0.005
      end
    done
  with exn -> cleanup_and_raise exn);

  flush_flight_state ();
  Trace.close trace;
  restore_signals ();
  match Hashtbl.find_opt memo root_key with
  | Some (Done art) ->
    {
      artifact = art;
      deps_by_rule;
      cache_hits = !cache_hits;
      execs_run = !execs_run;
    }
  | Some (Failed exn) -> cleanup_and_raise exn
  | _ -> failwith ("Sched.run: unfinished root key " ^ root_key))
