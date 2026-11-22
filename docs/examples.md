# Ravel Examples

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
