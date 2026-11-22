let overview_md = {|# Ravel — Architecture & Core Concepts

Ravel is a pure, content-addressed, effect-driven build orchestrator written in OCaml 5.

## How Ravel Works

1. **Direct-Style Algebraic Effects (`Effect.Deep`)**
   Build rules are standard OCaml functions—no `let*` monad plumbing and no static
   external DSL parser. When a rule performs `Effects.need`, `Effects.exec`,
   `Effects.read_file`, `Effects.oracle`, or `Effects.par`, the single-domain
   coordinator suspends the fiber, deduplicates shared DAG nodes (single-flight),
   detects cycles immediately, and resumes continuations as dependencies complete.

2. **Constructive Content-Addressed Store (`.ravel/cas/`)**
   Every build output (file or directory tree manifest) is hashed with **BLAKE3**
   and stored immutably under `.ravel/cas/<2-hex>/<62-hex>`. Workspace restoration
   uses `ioctl(FICLONE)` copy-on-write reflinks where supported, falling back to
   hardlinks or buffered copies.

3. **Crash-Safe Trace WAL & Snapshot (`.ravel/trace.log`, `.ravel/trace.snap`)**
   Each rule records its ordered observations (`Obs_file_read`, `Obs_need`,
   `Obs_need_cutoff`, `Obs_oracle`, `Obs_exec`). Frames are checksummed with a
   4-byte BLAKE3 tag; incomplete writes from crashes are automatically truncated on
   the next startup and compacted on clean exit.

4. **Early Cutoff (`need_cutoff` + `cutoff_fn`)**
   Producers can attach a `cutoff_fn` (for example hashing a `.fsti`, `.cmi`, or
   `.h` interface). Consumers calling `Effects.need_cutoff` skip rebuilding
   whenever an upstream implementation changes without altering its cutoff digest.

5. **Process Group Isolation & Memory Thermostat**
   Subprocesses launch via `posix_spawn` (or `fork`+`chdir` when `cwd` is set)
   in their own `PGID`, so signals/failures kill entire solver subprocess trees.
   Kernel `wait4` reports `ru_maxrss` per tag, and the scheduler throttles heavy
   jobs against `/proc/meminfo` (`MemAvailable`) and cgroup v2 memory limits.

6. **Standalone SDK Bootstrapping**
   `ravel` embeds `Ravel_kernel` and `Ravel_std` inside the CLI binary. If your
   system lacks `opam`, `dune`, or `ocamlfind`, `ravel` compiles the embedded SDK
   once per host `ocamlopt`/`ocamlc` version into `$XDG_CACHE_HOME/ravel/sdk/`.
|}

let guide_md = {|# Writing a `build.ml`

Every project defines a `build.ml` (or `Ravel.ml`) at its root.

## Minimal Structure

```ocaml
open Ravel_kernel
open Ravel_std

let () =
  let reg = Sched.create_registry () in
  let env = Env.inherit_vars ["PATH"] in

  Sched.add_rule reg "all" (fun () ->
    let src = Effects.read_file "input.txt" in
    let inp = Artifact.of_file "input.txt" in
    List.hd (Effects.exec
      ~tag:"gen"
      ~env
      ~inputs:[inp]
      ~outputs:["dist/out.txt"]
      "sh" ["-c"; Printf.sprintf "printf '%s' > dist/out.txt" src])
  );

  Driver.main reg ~default_target:"all"
```

## Key Patterns

### 1. Dynamic Pattern Rules (`Sched.add_matcher`)
Use `add_matcher` instead of listing every module manually:

```ocaml
Sched.add_matcher reg (fun key ->
  if String.starts_with ~prefix:"obj:" key then
    let src = String.sub key 4 (String.length key - 4) in
    let out = "dist/obj/" ^ Filename.chop_extension (Filename.basename src) ^ ".o" in
    Some (fun () -> Cc.compile ~env ~cflags:["-O2"] ~out src)
  else None)
```

### 2. Parallel Fan-Out (`Effects.par` / `Effects.par_map`)
```ocaml
let objs = Effects.par_map (fun src -> Effects.need ("obj:" ^ src)) sources in
Cc.link ~env ~out:"dist/app" objs
```

### 3. Interface Early Cutoff (`Effects.need_cutoff` + `~cutoff_fn`)
```ocaml
let cutoff_fn _ =
  if Sys.file_exists iface_path then Some (Digest.file iface_path) else None
in
Effects.exec ~cutoff_fn ~outputs:[out] ...
```
Downstream rules calling `Effects.need_cutoff "mod:Foo"` stay cached when `Foo`
rebuilds with an unchanged interface digest.

### 4. Caching Shell Probes (`Effects.oracle` / `Env.capture_shell`)
Never run `opam env` or `fstar.exe --ocamlenv` on every rule directly via `Sys.command`;
wrap them in `Env.capture_shell` or `Effects.oracle` so they execute once per input
signature and integrate with trace invalidation.

### 5. Diagnostic Workflows
* `ravel dry-run` — inspect planned commands without executing anything
* `ravel why <target>` — trace the exact input/dependency chain forcing a rebuild
* `ravel audit <target>` — list all reachable rules, binaries, files, and env keys
* `ravel trust [--strict] [--deep] <target>` — inspect TCB boundaries, admits, unsafe flags, `--report_assumes`, and `--custard_warn_any`
* `ravel perf [target] [--queries [filter]]` & `ravel baseline save` — compute DAG critical path, inspect slow F* SMT VCs, and detect proof regressions
* `ravel replay [target]` — verify bit-for-bit build determinism via uncached replay
* `ravel profile <module>` — profile F* per-declaration timing and compiler phases
* `ravel quake <module> [--runs N]` — run parallel Z3 random-seed sweeps to detect proof flakiness
* `ravel graph <target> | dot -Tsvg > dag.svg` — visualize the build DAG
* `ravel stats` — inspect slowest rules, peak RSS, and CAS size
* `ravel test [filter] [--list]` — run test suite or filtered tests
* `ravel watch [target]` — watch audited inputs & `Ravel.ml` and rebuild on edits
* `ravel cache [status|clean]` — inspect or clean the cross-project shared CAS
* `ravel doctor` — inspect toolchain health, F*/Z3 versions, memory thermostat, and Shared CAS
* `ravel gc --prune` — garbage-collect unreferenced CAS blobs

### 6. Modular Project Organization (`ravel/*.ml`)
When `Ravel.ml` grows large, place helper modules under `ravel/` (e.g. `ravel/c_rules.ml`, `ravel/pipeline.mli`, `ravel/pipeline.ml`).
Ravel automatically topo-sorts dependencies via `ocamldep`, stages them with line directives in `.ravel/driver/`, and makes them directly accessible inside `Ravel.ml` with zero workspace clutter.

### 7. Expect-Fail / Negative Tests (`Effects.expect_fail`)
```ocaml
Sched.add_test reg "neg_syntax_trap" (fun () ->
  Effects.expect_fail
    ~inputs:[Artifact.of_file "tests/bad.csm"]
    ~expect_any:["Syntax error"; "Error 168"]
    "causmc" ["tests/bad.csm"])
```
|}

let api_md = {|# Ravel API Reference

## `Ravel_kernel`

### `Digest`
* `type t` (256-bit BLAKE3)
* `equal : t -> t -> bool`, `compare : t -> t -> int`
* `to_hex : t -> string`, `of_hex : string -> t`
* `to_raw_bytes : t -> string`, `of_raw_bytes : string -> t`
* `bytes : bytes -> t`, `string : string -> t`, `file : string -> t`, `dir_tree : string -> t`
* `Digest.Builder`: `create`, `add_str`, `add_int`, `add_digest`, `add_opt_str`, `add_str_list`, `add_kv_sorted`, `finish`

### `Artifact`
* `type kind = File | Dir_tree`
* `type t = { path : string; kind : kind; content_hash : Digest.t; cutoff_hash : Digest.t option }`
* `of_file : ?cutoff:Digest.t -> string -> t`
* `of_dir : ?cutoff:Digest.t -> string -> t`
* `of_path : ?cutoff:Digest.t -> string -> t`
* `virtual_ : ?cutoff:Digest.t -> string -> t list -> t`
* `effective_hash : t -> Digest.t`

### `Effects`
* `need : string -> Artifact.t`
* `need_cutoff : string -> Artifact.t`
* `read_file : string -> string`
* `input_file : ?cutoff:Digest.t -> string -> Artifact.t`
* `input_files : string list -> Artifact.t list`
* `exec : ?tag:string -> ?env:(string * string) list -> ?cwd:string -> ?stdin:string -> ?inputs:Artifact.t list -> ?cutoff_fn:(Artifact.t list -> Digest.t option) -> ?mem_hint_kb:int -> ?filter_out:(string -> string option) -> ?ok_codes:int list -> ?check:(code:int -> stdout:string -> stderr:string -> (unit, string) result) -> outputs:string list -> string -> string list -> Artifact.t list`
* `exec1 : ?tag:string -> ?env:(string * string) list -> ?cwd:string -> ?stdin:string -> ?inputs:Artifact.t list -> ?cutoff_fn:(Artifact.t list -> Digest.t option) -> ?mem_hint_kb:int -> ?filter_out:(string -> string option) -> ?ok_codes:int list -> ?check:(code:int -> stdout:string -> stderr:string -> (unit, string) result) -> out:string -> string -> string list -> Artifact.t`
* `exec_unit : ?tag:string -> ?env:(string * string) list -> ?cwd:string -> ?stdin:string -> ?inputs:Artifact.t list -> ?mem_hint_kb:int -> ?filter_out:(string -> string option) -> ?ok_codes:int list -> ?check:(code:int -> stdout:string -> stderr:string -> (unit, string) result) -> ?name:string -> string -> string list -> Artifact.t`
* `expect_fail : ?tag:string -> ?env:(string * string) list -> ?cwd:string -> ?stdin:string -> ?inputs:Artifact.t list -> ?mem_hint_kb:int -> ?filter_out:(string -> string option) -> ?codes:int list -> ?expect_any:string list -> ?name:string -> string -> string list -> Artifact.t`
* `oracle : ?persist:bool -> id:string -> input:string -> (unit -> string) -> string`
* `par : (unit -> 'a) list -> 'a list`
* `par_map : ('a -> 'b) -> 'a list -> 'b list`

### `Sched`
* `create_registry : unit -> registry`
* `add_rule : registry -> string -> (unit -> Artifact.t) -> unit`
* `add_phony : registry -> string -> string list -> unit`
* `add_test : registry -> ?tags:string list -> string -> (unit -> Artifact.t) -> unit`
* `allow_trust : registry -> ?kind:string -> ?line:int -> reason:string -> string -> unit`
* `list_tests : registry -> test_entry list`
* `add_matcher : registry -> (string -> (unit -> Artifact.t) option) -> unit`
* `add_oracle : registry -> string -> (string -> string) -> unit`
* `default_config : ?state_dir:string -> unit -> config`
* `run : ?config:config -> registry -> string -> run_result`

### `Handlers` & `Driver`
* `Handlers.dry_run`, `Handlers.explain_why`, `Handlers.audit`, `Handlers.dot`, `Handlers.stats`, `Handlers.gc`
* `Driver.main : Sched.registry -> default_target:string -> unit`

---

## `Ravel_std`

### `Env`
* `current : unit -> t`, `inherit_vars : string list -> t`
* `get : string -> t -> string option`, `set : string -> string -> t -> t`, `prepend_path : string -> string -> t -> t`
* `detect_os : unit -> [ `Linux | `Android | `Macos ]`, `when_os : os -> (t -> t) -> t -> t`
* `require_tools : t -> string list -> (string * string) list`
* `capture_shell : ?id:string -> t -> string -> t`
* `run_capture : env:t -> ?cwd:string -> ?stdin:string -> string -> string list -> string`

### `Cc`
* `parse_makefile_deps : string -> (string * string list) list`
* `dep_scan : ?env:Env.t -> ?cc:string -> ?cflags:string list -> string -> string list`
* `obj_path : obj_dir:string -> string -> string`
* `compile : ?env:Env.t -> ?cc:string -> ?cflags:string list -> ?tag:string -> ?mem_hint_kb:int -> ?deps:Artifact.t list -> out:string -> string -> Artifact.t`
* `compile_many : ?env:Env.t -> ?cc:string -> ?cflags:string list -> ?tag:string -> ?mem_hint_kb:int -> ?deps:Artifact.t list -> obj_dir:string -> string list -> Artifact.t list`
* `register_tree : ?rule_prefix:string -> ?env:Env.t -> ?cc:string -> ?cflags:string list -> ?tag:string -> ?mem_hint_kb:int -> ?deps:Artifact.t list -> obj_dir:string -> Sched.registry -> string list -> unit`
* `archive : ?env:Env.t -> ?ar:string -> ?tag:string -> out:string -> Artifact.t list -> Artifact.t`
* `link : ?env:Env.t -> ?cc:string -> ?ldflags:string list -> ?tag:string -> ?strip:bool -> ?mem_hint_kb:int -> ?inputs:Artifact.t list -> out:string -> Artifact.t list -> Artifact.t`

### `Ocaml`
* `ocamlfind_query`, `parse_ocamldep`, `dep_scan`, `menhir`, `ocamllex`, `compile_cmi`, `compile_opt`, `register_tree`, `link_opt`, `archive_cmxa`

### `Fstar`
* `parse_dep_full`, `dep_full`, `check` (`.checked` with `.fsti` cutoff), `extract_ocaml`, `extract_krml`, `krml_emit_c`, `runtime_app_dir`

### `Rocq`
* `parse_coqdep`, `coqdep`, `compile`

### `Cadical`
* `type status = Sat | Unsat | Unknown of int`
* `dimacs : num_vars:int -> int list list -> string`
* `write_dimacs : path:string -> num_vars:int -> int list list -> unit`
* `solve : ?env:Env.t -> ?cadical:string -> ?flags:string list -> string -> status * string * string`
* `prove_unsat : ?env:Env.t -> ?cadical:string -> ?binary:bool -> ?flags:string list -> ?mem_hint_kb:int -> out_lrat:string -> string -> Artifact.t`
* `doctor_check`
|}

let examples_md = {|# Ravel Examples

## 1. C Project with Header Dep Scanning

```ocaml
open Ravel_kernel
open Ravel_std

let () =
  let reg = Sched.create_registry () in
  let env = Env.inherit_vars ["PATH"; "TMPDIR"] in
  let cflags = ["-O2"; "-Wall"; "-Iinclude"] in
  let srcs = ["src/main.c"; "src/util.c"] in

  Sched.add_matcher reg (fun key ->
    if String.starts_with ~prefix:"obj:" key then
      let src = String.sub key 4 (String.length key - 4) in
      let out = "dist/" ^ Filename.chop_extension (Filename.basename src) ^ ".o" in
      Some (fun () -> Cc.compile ~env ~cc:"clang" ~cflags ~out src)
    else None);

  Sched.add_rule reg "all" (fun () ->
    let objs = Effects.par_map (fun s -> Effects.need ("obj:" ^ s)) srcs in
    Cc.link ~env ~cc:"clang" ~out:"dist/app" objs);

  Driver.main reg ~default_target:"all"
```

## 2. F* Verification + OCaml Extraction + Termux Shim

```ocaml
open Ravel_kernel
open Ravel_std

let () =
  let reg = Sched.create_registry () in
  let base_env =
    Env.current ()
    |> Env.when_os `Android (Env.set "LD_PRELOAD" "/system/lib64/libm.so")
  in
  let includes = ["src/spec"; "src/proof"] in
  let warn_error = "-271-272-241" in

  Sched.add_rule reg "verify" (fun () ->
    let env = Env.capture_shell base_env "fstar.exe --ocamlenv" in
    let graph = Fstar.dep_full ~env ~includes "src/Main.fst" in
    let _ = graph in
    Fstar.check ~env ~includes ~cache_dir:".cache" ~warn_error
      ~out:".cache/Main.fst.checked" "src/Main.fst");

  Sched.add_rule reg "extract" (fun () ->
    let env = Env.capture_shell base_env "fstar.exe --ocamlenv" in
    let checked = Effects.need_cutoff "verify" in
    Fstar.extract_ocaml ~env ~includes ~cache_dir:".cache" ~warn_error
      ~inputs:[checked] ~out_dir:"dist/ocaml" "src/Main.fst");

  Driver.main reg ~default_target:"verify"
```

## 3. Rocq Theory Build

```ocaml
open Ravel_kernel
open Ravel_std

let () =
  let reg = Sched.create_registry () in
  let env = Env.inherit_vars ["PATH"; "ROCQLIB"] in
  let files = ["theories/Base.v"; "theories/Main.v"] in

  Sched.add_matcher reg (fun key ->
    if String.ends_with ~suffix:".vo" key then
      let v = Filename.chop_extension key ^ ".v" in
      Some (fun () ->
        let deps =
          Rocq.coqdep ~env files
          |> List.assoc_opt key
          |> Option.value ~default:[]
          |> List.filter (String.ends_with ~suffix:".vo")
        in
        let dep_arts = Effects.par_map Effects.need_cutoff deps in
        Rocq.compile ~env ~inputs:dep_arts ~out:key v)
    else None);

  Sched.add_rule reg "all" (fun () -> Effects.need "theories/Main.vo");
  Driver.main reg ~default_target:"all"
```
|}

let readme_md = {|# Ravel Documentation

Generated by `ravel docs --write`.

* [Overview & Architecture](overview.md)
* [Writing `build.ml`](guide.md)
* [API Reference (`Ravel_kernel` & `Ravel_std`)](api.md)
* [Examples (C, F*, Rocq)](examples.md)
|}

let topics = [
  ("overview", "Architecture & Core Concepts", overview_md);
  ("guide", "Writing build.ml", guide_md);
  ("api", "Ravel_kernel & Ravel_std API Reference", api_md);
  ("examples", "Project Recipes (C, F*, Rocq)", examples_md);
]

let all_md () =
  String.concat "\n---\n\n" (List.map (fun (_, _, body) -> body) topics)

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

let write_file path content =
  ensure_dir (Filename.dirname path);
  Out_channel.with_open_bin path (fun oc -> output_string oc content)

let print_usage () =
  print_endline
{|USAGE:
  ravel docs [topic] [--out FILE | --write [DIR]]

TOPICS:
  overview   How Ravel works (effects, CAS, trace WAL, cutoff, thermostat)
  guide      How to write and structure build.ml
  api        Complete Ravel_kernel & Ravel_std API reference
  examples   Copy-pasteable recipes (C, F*, Rocq)
  all        Full reference manual (default)

OPTIONS:
  --out FILE     Write selected topic (or all) to a single Markdown file
  --write [DIR]  Write full multi-file Markdown docs into DIR (default: docs)
  -h, --help     Show this help|}

let run args =
  let topic = ref None in
  let out_file = ref None in
  let write_dir = ref None in
  let rec parse = function
    | [] -> ()
    | ("-h" | "--help") :: _ -> print_usage (); exit 0
    | "--out" :: f :: rest -> out_file := Some f; parse rest
    | "--write" :: d :: rest when String.length d > 0 && d.[0] <> '-' ->
      write_dir := Some d; parse rest
    | "--write" :: rest ->
      write_dir := Some "docs"; parse rest
    | x :: _ when String.length x > 0 && x.[0] = '-' ->
      prerr_endline ("ravel docs: unknown option: " ^ x);
      exit 2
    | t :: rest ->
      topic := Some t; parse rest
  in
  parse args;
  match !write_dir with
  | Some dir ->
    ensure_dir dir;
    write_file (Filename.concat dir "README.md") readme_md;
    List.iter (fun (slug, _, body) ->
      write_file (Filename.concat dir (slug ^ ".md")) body
    ) topics;
    Printf.printf "Wrote Ravel documentation to %s/ (README.md, overview.md, guide.md, api.md, examples.md)\n" dir
  | None ->
    let content =
      match !topic with
      | None | Some "all" -> all_md ()
      | Some "list" ->
        String.concat "\n" (List.map (fun (s, desc, _) -> Printf.sprintf "  %-10s %s" s desc) topics) ^ "\n"
      | Some t ->
        (match List.find_opt (fun (slug, _, _) -> slug = t) topics with
        | Some (_, _, body) -> body
        | None ->
          prerr_endline ("ravel docs: unknown topic '" ^ t ^ "'. Valid topics: overview, guide, api, examples, all");
          exit 2)
    in
    (match !out_file with
    | Some path ->
      write_file path content;
      Printf.printf "Wrote %s\n" path
    | None ->
      print_string content)
