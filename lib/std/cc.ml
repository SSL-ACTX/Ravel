open Ravel_kernel

let split_ws s =
  let len = String.length s in
  let rec skip i =
    if i >= len then len
    else match s.[i] with ' ' | '\t' | '\r' -> skip (i + 1) | _ -> i
  in
  let rec take i =
    if i >= len then len
    else match s.[i] with ' ' | '\t' | '\r' -> i | _ -> take (i + 1)
  in
  let rec loop i acc =
    let i = skip i in
    if i >= len then List.rev acc
    else
      let j = take i in
      loop j (String.sub s i (j - i) :: acc)
  in
  loop 0 []

let parse_makefile_deps raw =
  (* Join backslash-newline continuations *)
  let buf = Buffer.create (String.length raw) in
  let len = String.length raw in
  let rec join i =
    if i >= len then ()
    else if raw.[i] = '\\' && i + 1 < len && raw.[i + 1] = '\n' then begin
      Buffer.add_char buf ' ';
      join (i + 2)
    end else if raw.[i] = '\\' && i + 2 < len && raw.[i + 1] = '\r' && raw.[i + 2] = '\n' then begin
      Buffer.add_char buf ' ';
      join (i + 3)
    end else begin
      Buffer.add_char buf raw.[i];
      join (i + 1)
    end
  in
  join 0;
  let joined = Buffer.contents buf in
  String.split_on_char '\n' joined
  |> List.concat_map (fun line ->
    let t = String.trim line in
    if t = "" || t.[0] = '#' then []
    else
      match String.index_opt t ':' with
      | None -> []
      | Some idx ->
        let lhs = String.sub t 0 idx |> split_ws in
        let rhs = String.sub t (idx + 1) (String.length t - idx - 1) |> split_ws in
        List.map (fun target -> (target, rhs)) lhs)

let extract_include_dirs cflags src =
  let rec loop acc = function
    | [] -> List.rev acc
    | "-I" :: dir :: rest -> loop (dir :: acc) rest
    | "-isystem" :: dir :: rest -> loop (dir :: acc) rest
    | f :: rest when String.starts_with ~prefix:"-I" f && String.length f > 2 ->
      loop (String.sub f 2 (String.length f - 2) :: acc) rest
    | _ :: rest -> loop acc rest
  in
  Filename.dirname src :: loop [] cflags
  |> List.sort_uniq String.compare

let hash_tree_with_exts ~tag ~exts dirs =
  let b = Digest.Builder.create tag in
  let files = ref [] in
  let rec walk dir =
    if Sys.file_exists dir && Sys.is_directory dir then
      Sys.readdir dir
      |> Array.to_list
      |> List.sort String.compare
      |> List.iter (fun name ->
        let full = Filename.concat dir name in
        match (Unix.lstat full).Unix.st_kind with
        | Unix.S_DIR -> walk full
        | Unix.S_REG when List.exists (fun ext -> String.ends_with ~suffix:ext name) exts ->
          files := full :: !files
        | _ -> ())
  in
  List.iter walk dirs;
  let sorted = List.sort_uniq String.compare !files in
  Digest.Builder.add_int b (List.length sorted);
  List.iter (fun path ->
    Digest.Builder.add_str b path;
    Digest.Builder.add_digest b (Digest.file path)
  ) sorted;
  Digest.Builder.finish b

let tool_fingerprint env prog =
  let resolved =
    if String.contains prog '/' then Some prog
    else
      match Env.get "PATH" env with
      | None -> None
      | Some p ->
        String.split_on_char ':' p
        |> List.find_map (fun d ->
          let full = Filename.concat d prog in
          if Sys.file_exists full && not (Sys.is_directory full) then Some full else None)
  in
  match resolved with
  | None -> prog
  | Some p ->
    try
      let rp = Unix.realpath p in
      let st = Unix.stat rp in
      Printf.sprintf "%s:%d:%d:%.3f" rp st.Unix.st_ino st.Unix.st_size st.Unix.st_mtime
    with _ -> p

let dep_scan ?(env = Env.current ()) ?(cc = "cc") ?(cflags = []) src =
  let src_content = Effects.read_file src in
  let inc_dirs = extract_include_dirs cflags src in
  let hdr_sig = hash_tree_with_exts ~tag:"HDR_V1" ~exts:[".h"; ".hh"; ".hpp"; ".inc"] inc_dirs in
  let cc_sig = tool_fingerprint env cc in
  let input =
    String.concat "\000" ([cc_sig; src; src_content; Digest.to_raw_bytes hdr_sig] @ cflags)
  in
  let raw =
    Effects.oracle ~persist:true ~id:"cc.dep_scan" ~input (fun () ->
      Env.run_capture ~env cc (cflags @ ["-MM"; src]))
  in
  match parse_makefile_deps raw with
  | (_, deps) :: _ -> deps
  | [] -> [src]

let obj_path ~obj_dir src =
  let clean_src =
    if String.starts_with ~prefix:"./" src then
      String.sub src 2 (String.length src - 2)
    else src
  in
  let stem =
    try Filename.chop_extension clean_src
    with Invalid_argument _ -> clean_src
  in
  let mangled =
    String.map (function '/' | '\\' | ':' -> '_' | c -> c) stem
  in
  Filename.concat obj_dir (mangled ^ ".o")

let compile
    ?(env = Env.current ())
    ?(cc = "cc")
    ?(cflags = [])
    ?(tag = "cc")
    ?(mem_hint_kb = 65536)
    ?(deps = [])
    ~out
    src
  =
  let scanned_deps = dep_scan ~env ~cc ~cflags src in
  let header_inputs =
    List.map (fun p ->
      ignore (Effects.read_file p);
      Artifact.of_file p
    ) scanned_deps
  in
  let args = cflags @ ["-c"; src; "-o"; out] in
  Effects.exec1 ~tag ~env ~inputs:(header_inputs @ deps) ~mem_hint_kb ~out cc args

let compile_many
    ?(env = Env.current ())
    ?(cc = "cc")
    ?(cflags = [])
    ?(tag = "cc")
    ?(mem_hint_kb = 65536)
    ?(deps = [])
    ~obj_dir
    srcs
  =
  Effects.par_map (fun src ->
    let out = obj_path ~obj_dir src in
    compile ~env ~cc ~cflags ~tag ~mem_hint_kb ~deps ~out src
  ) srcs

let register_tree
    ?(rule_prefix = "cc:")
    ?(env = Env.current ())
    ?(cc = "cc")
    ?(cflags = [])
    ?(tag = "cc")
    ?(mem_hint_kb = 65536)
    ?(deps = [])
    ~obj_dir
    reg
    srcs
  =
  let src_tbl = Hashtbl.create 32 in
  List.iter (fun src -> Hashtbl.replace src_tbl src ()) srcs;
  Sched.add_matcher reg (fun key ->
    if String.starts_with ~prefix:rule_prefix key then
      let src =
        String.sub key (String.length rule_prefix) (String.length key - String.length rule_prefix)
      in
      if Hashtbl.mem src_tbl src then
        let out = obj_path ~obj_dir src in
        Some (fun () -> compile ~env ~cc ~cflags ~tag ~mem_hint_kb ~deps ~out src)
      else None
    else None)

let archive ?(env = Env.current ()) ?(ar = "ar") ?(tag = "ar") ~out objs =
  Effects.exec1 ~tag ~env ~inputs:objs ~out ar ("rcs" :: out :: List.map (fun (a : Artifact.t) -> a.path) objs)

let link
    ?(env = Env.current ())
    ?(cc = "cc")
    ?(ldflags = [])
    ?(tag = "ld")
    ?(strip = false)
    ?(mem_hint_kb = 65536)
    ?(inputs = [])
    ~out
    objs
  =
  let strip_flags =
    if strip && not (List.mem "-g" ldflags) then
      match Env.detect_os () with
      | `Macos -> ["-Wl,-S"]
      | `Linux | `Android -> ["-s"]
    else []
  in
  let args =
    List.map (fun (a : Artifact.t) -> a.path) objs @ ldflags @ strip_flags @ ["-o"; out]
  in
  Effects.exec1 ~tag ~env ~inputs:(objs @ inputs) ~mem_hint_kb ~out cc args
