open Ravel_kernel

let discover_crate_files ?manifest crate_dir =
  let manifest_path =
    match manifest with
    | Some m -> m
    | None -> Filename.concat crate_dir "Cargo.toml"
  in
  let base_dir = Filename.dirname manifest_path in
  let top_files =
    [manifest_path; Filename.concat base_dir "Cargo.lock"; Filename.concat base_dir "build.rs"]
    |> List.filter (fun p -> Sys.file_exists p && not (Sys.is_directory p))
  in
  let src_rs = Fs.glob ~recursive:true ~ext:".rs" (Filename.concat base_dir "src") in
  let test_rs = Fs.glob ~recursive:true ~ext:".rs" (Filename.concat base_dir "tests") in
  (top_files @ src_rs @ test_rs)
  |> List.sort_uniq String.compare

let sources ?manifest crate_dir =
  let id =
    match manifest with
    | Some m -> "cargo.sources:" ^ m
    | None -> "cargo.sources:" ^ crate_dir
  in
  let raw =
    Effects.oracle ~persist:false ~id ~input:"" (fun () ->
      discover_crate_files ?manifest crate_dir |> String.concat "\000")
  in
  let paths =
    String.split_on_char '\000' raw
    |> List.filter (fun s -> s <> "")
  in
  Effects.input_files paths

let build
    ?(env = Env.current ())
    ?(cargo = "cargo")
    ?(release = true)
    ?manifest
    ?target
    ?(flags = [])
    ?(mem_hint_kb = 128_000)
    ?(deps = [])
    ~bin
    ~out
    crate_dir
  =
  let manifest_path =
    match manifest with
    | Some m -> m
    | None -> Filename.concat crate_dir "Cargo.toml"
  in
  let base_dir = Filename.dirname manifest_path in
  let src_arts = sources ~manifest:manifest_path crate_dir in
  let resolved_cargo = Proc.resolve_prog_in_env env cargo in
  let cargo_inp =
    if Sys.file_exists resolved_cargo && not (Sys.is_directory resolved_cargo) then
      [Effects.input_file resolved_cargo]
    else []
  in
  let profile = if release then "release" else "debug" in
  let target_dir =
    match Env.get "CARGO_TARGET_DIR" env with
    | Some d when d <> "" -> d
    | _ -> Filename.concat base_dir "target"
  in
  let build_args =
    [resolved_cargo; "build"]
    @ (if release then ["--release"] else [])
    @ ["--manifest-path"; manifest_path]
    @ (match target with Some t -> ["--target"; t] | None -> [])
    @ flags
  in
  let build_cmd = String.concat " " (List.map Filename.quote build_args) in
  let copy_cmd =
    match target with
    | Some t ->
      let cand = Filename.concat (Filename.concat (Filename.concat target_dir t) profile) bin in
      Printf.sprintf "cp -f %s %s" (Filename.quote cand) (Filename.quote out)
    | None ->
      let direct = Filename.concat (Filename.concat target_dir profile) bin in
      let glob_pat =
        Printf.sprintf "%s/*/%s/%s"
          (Filename.quote target_dir) (Filename.quote profile) (Filename.quote bin)
      in
      Printf.sprintf
        "for cand in %s %s; do if [ -f \"$cand\" ] && [ -x \"$cand\" ]; then cp -f \"$cand\" %s && exit 0; fi; done; echo %s >&2; exit 1"
        (Filename.quote direct)
        glob_pat
        (Filename.quote out)
        (Filename.quote (Printf.sprintf "cargo build succeeded but binary '%s' was not found under %s" bin target_dir))
  in
  let sh_cmd = build_cmd ^ " && " ^ copy_cmd in
  Effects.exec1
    ~tag:"cargo"
    ~env
    ~inputs:(cargo_inp @ src_arts @ deps)
    ~mem_hint_kb
    ~out
    "sh" ["-c"; sh_cmd]

let test
    ?(env = Env.current ())
    ?(cargo = "cargo")
    ?manifest
    ?(flags = [])
    ?(mem_hint_kb = 128_000)
    ?(deps = [])
    crate_dir
  =
  let manifest_path =
    match manifest with
    | Some m -> m
    | None -> Filename.concat crate_dir "Cargo.toml"
  in
  let src_arts = sources ~manifest:manifest_path crate_dir in
  let resolved_cargo = Proc.resolve_prog_in_env env cargo in
  let args = ["test"; "--manifest-path"; manifest_path] @ flags in
  Effects.exec_unit
    ~tag:"cargo-test"
    ~env
    ~inputs:(src_arts @ deps)
    ~mem_hint_kb
    ~name:("cargo-test:" ^ manifest_path)
    resolved_cargo
    args
