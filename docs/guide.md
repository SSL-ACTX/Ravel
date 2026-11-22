# Writing a `build.ml`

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
* `ravel graph <target> | dot -Tsvg > dag.svg` — visualize the build DAG
* `ravel stats` — inspect slowest rules, peak RSS, and CAS size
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
