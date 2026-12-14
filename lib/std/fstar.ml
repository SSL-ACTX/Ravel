open Ravel_kernel

let parse_dep_full = Cc.parse_makefile_deps

let contains_sub ~sub s =
  let slen = String.length sub in
  let len = String.length s in
  if slen = 0 then true
  else if slen > len then false
  else
    let rec check i =
      if i + slen > len then false
      else if String.sub s i slen = sub then true
      else check (i + 1)
    in
    check 0

let suppress_krml_warnings line =
  if contains_sub ~sub:"Warning 4: in top-level declaration" line
     || (contains_sub ~sub:"Warning 15:" line && contains_sub ~sub:"is not Low*" line)
     || contains_sub ~sub:"Warning 20: in top-level declaration" line
     || (contains_sub ~sub:"Cannot re-check" line && contains_sub ~sub:"as valid Low*" line)
  then None
  else Some line

let inc_flags includes = List.concat_map (fun d -> ["--include"; d]) includes

let hash_fst_dirs dirs extra_files =
  let b = Digest.Builder.create "FST_TREE_V1" in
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
        | Unix.S_REG when String.ends_with ~suffix:".fst" name || String.ends_with ~suffix:".fsti" name ->
          files := full :: !files
        | _ -> ())
  in
  List.iter walk dirs;
  List.iter (fun f -> if Sys.file_exists f && not (Sys.is_directory f) then files := f :: !files) extra_files;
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

let expand_include ?(env = Env.current ()) ?(fstar = "fstar.exe") dirs =
  if dirs = [] then []
  else
    let tool_sig = tool_fingerprint env fstar in
    let collected = ref [] in
    List.iter (fun dir ->
      let inc_file = Filename.concat dir "fstar.include" in
      let inc_sig =
        if Sys.file_exists inc_file && not (Sys.is_directory inc_file) then
          Digest.to_raw_bytes (Digest.file inc_file)
        else ""
      in
      let raw =
        Effects.oracle ~persist:true ~id:"fstar.expand_include"
          ~input:(String.concat "\000" [tool_sig; dir; inc_sig])
          (fun () ->
            try Env.run_capture ~env fstar ["--expand_include"; dir]
            with _ -> dir)
      in
      let lines =
        String.split_on_char '\n' raw
        |> List.map String.trim
        |> List.filter (fun l -> l <> "" && Sys.file_exists l && Sys.is_directory l)
      in
      let dirs_found = if lines = [] then [dir] else lines in
      collected := !collected @ dirs_found
    ) dirs;
    List.sort_uniq String.compare !collected

let dep_full_many
    ?(env = Env.current ())
    ?(fstar = "fstar.exe")
    ?(includes = [])
    ?cache_dir
    ?(flags = [])
    entries
  =
  if entries = [] then []
  else begin
    let cache_flags = match cache_dir with Some d -> ["--cache_dir"; d] | None -> [] in
    let scan_dirs = (List.map Filename.dirname entries @ includes) |> List.sort_uniq String.compare in
    let tree_sig = hash_fst_dirs scan_dirs entries in
    let tool_sig = tool_fingerprint env fstar in
    let input =
      String.concat "\000" ([tool_sig; Digest.to_raw_bytes tree_sig] @ cache_flags @ includes @ flags @ entries)
    in
    let raw =
      Effects.oracle ~persist:true ~id:"fstar.dep_full" ~input (fun () ->
        Env.run_capture ~env fstar (cache_flags @ inc_flags includes @ flags @ ["--dep"; "full"] @ entries))
    in
    parse_dep_full raw
  end

let dep_full
    ?(env = Env.current ())
    ?(fstar = "fstar.exe")
    ?(includes = [])
    ?cache_dir
    ?(flags = [])
    entry
  =
  dep_full_many ~env ~fstar ~includes ?cache_dir ~flags [entry]

let check
    ?(env = Env.current ())
    ?(fstar = "fstar.exe")
    ?(includes = [])
    ?(cache_dir = ".cache")
    ?warn_error
    ?(flags = [])
    ?(query_stats = true)
    ?(mem_hint_kb = 128_000)
    ?(deps = [])
    ~out
    src
  =
  let flags =
    if query_stats && not (List.mem "--query_stats" flags) then "--query_stats" :: flags
    else flags
  in
  let is_query_stat_line line =
    let t = String.trim line in
    let has s sub =
      let sl = String.length s and su = String.length sub in
      let rec lp i = if i + su > sl then false else if String.sub s i su = sub then true else lp (i + 1) in
      sl >= su && lp 0
    in
    has t "Query-stats ("
    || String.starts_with ~prefix:"Creating new z3proc" t
    || String.starts_with ~prefix:"Killing old z3proc" t
    || (String.length t > 0 && t.[0] = '(' && String.contains t ','
        && has t "milliseconds" && (has t "fuel " || has t "rlimit "))
  in
  ignore (Effects.read_file src);
  let fsti =
    if String.ends_with ~suffix:".fst" src then Some (src ^ "i")
    else None
  in
  let fsti_exists =
    match fsti with
    | Some p when Sys.file_exists p && not (Sys.is_directory p) ->
      ignore (Effects.read_file p);
      Some p
    | _ -> None
  in
  let cutoff_fn _ = Option.map Digest.file fsti_exists in
  let warn_flags = match warn_error with Some w -> ["--warn_error"; w] | None -> [] in
  let msg_flags =
    if List.mem "--message_format" flags then [] else ["--message_format"; "json"]
  in
  let log_flags =
    if List.mem "--log_failing_queries" flags || List.mem "--log_queries" flags then []
    else ["--log_failing_queries"]
  in
  let args =
    ["-c"; "--cache_dir"; cache_dir] @ warn_flags @ msg_flags @ log_flags @ inc_flags includes @ flags @ [src]
  in
  let inputs =
    (Artifact.of_file src :: deps)
    @ (match fsti_exists with Some p when p <> src -> [Artifact.of_file p] | _ -> [])
  in
  List.hd (Effects.exec ~tag:"fstar" ~filter_out:(fun line -> if is_query_stat_line line then None else Some line) ~env ~inputs ~cutoff_fn ~mem_hint_kb ~outputs:[out] fstar args)

let normalize_dir_prefix d =
  let len = String.length d in
  if len > 1 && d.[len - 1] = '/' then String.sub d 0 (len - 1) else d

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

let contains_substring s sub =
  let sl = String.length s and su = String.length sub in
  if su = 0 then true
  else if su > sl then false
  else
    let rec lp i =
      if i + su > sl then false
      else if String.sub s i su = sub then true
      else lp (i + 1)
    in
    lp 0

let write_file_atomic ~dst data =
  ensure_dir (Filename.dirname dst);
  let tmp = dst ^ Printf.sprintf ".tmp.%d" (Unix.getpid ()) in
  Out_channel.with_open_bin tmp (fun oc -> Out_channel.output_string oc data);
  (try Unix.chmod tmp 0o644 with Unix.Unix_error _ -> ());
  Unix.rename tmp dst

let ensure_file_copied ~src ~dst =
  ensure_dir (Filename.dirname dst);
  let need_copy =
    if not (Sys.file_exists dst) then true
    else
      try Digest.file src <> Digest.file dst with _ -> true
  in
  if need_copy then begin
    let data = In_channel.with_open_bin src In_channel.input_all in
    write_file_atomic ~dst data
  end

let fstar_arch_version_tag ~env ~fstar =
  let raw =
    try Env.run_capture ~env fstar ["--version"]
    with _ -> ""
  in
  let lines = String.split_on_char '\n' raw |> List.map String.trim in
  let ver =
    match List.find_opt (String.starts_with ~prefix:"F* ") lines with
    | Some l -> String.trim (String.sub l 3 (String.length l - 3))
    | None -> "unknown"
  in
  let plat =
    match List.find_opt (String.starts_with ~prefix:"platform=") lines with
    | Some l -> String.trim (String.sub l 9 (String.length l - 9))
    | None ->
      match Env.detect_os () with
      | `Android -> "Android"
      | `Linux -> "Linux"
      | `Macos -> "Macos"
  in
  let sanitize s =
    String.map (fun c ->
      match c with
      | 'a'..'z' | 'A'..'Z' | '0'..'9' | '.' | '_' | '-' -> c
      | _ -> '_'
    ) s
  in
  Printf.sprintf "%s-fstar-%s" (sanitize plat) (sanitize ver)

let register_tree
    ?(rule_prefix = "fstar:")
    ?(env = Env.current ())
    ?(fstar = "fstar.exe")
    ?(includes = [])
    ?(cache_dir = ".cache")
    ?warn_error
    ?(already_cached = [])
    ?perma_dir
    ?(perma = [])
    ?(flags = [])
    ?(mem_hint_kb = 160_000)
    reg
    entries
  =
  let cache_norm = normalize_dir_prefix cache_dir in
  let arch_ver_tag = lazy (fstar_arch_version_tag ~env ~fstar) in
  let effective_perma () =
    let cli_pats =
      match Sys.getenv_opt "RAVEL_PERMA" with
      | Some s ->
        String.split_on_char ',' s
        |> List.map String.trim
        |> List.filter (fun p -> p <> "")
      | None -> []
    in
    let pats = perma @ cli_pats in
    let base_dir_opt =
      match Sys.getenv_opt "RAVEL_PERMA_DIR" with
      | Some d when String.trim d <> "" -> Some (normalize_dir_prefix (String.trim d))
      | _ ->
        match perma_dir with
        | Some d when String.trim d <> "" -> Some (normalize_dir_prefix (String.trim d))
        | _ -> if cli_pats <> [] then Some ".checked_perma" else None
    in
    let dir_opt =
      Option.map (fun d -> Filename.concat d (Lazy.force arch_ver_tag)) base_dir_opt
    in
    let refresh = Sys.getenv_opt "RAVEL_REFRESH_PERMA" = Some "1" in
    (base_dir_opt, dir_opt, pats, refresh)
  in
  let matches_perma pats src target =
    let base = Filename.basename target in
    List.exists (fun pat -> contains_substring src pat || contains_substring base pat) pats
  in
  let already_flags =
    if already_cached = [] then []
    else ["--already_cached"; String.concat "," already_cached]
  in
  let full_flags = already_flags @ flags in
  let is_project_target target =
    String.starts_with ~prefix:(cache_norm ^ "/") target || not (Sys.file_exists target)
  in
  let scan_dirs = (List.map Filename.dirname entries @ includes) |> List.sort_uniq String.compare in
  let cached_graph : (Digest.t * (string, string * string list) Hashtbl.t) option ref = ref None in
  let get_graph () =
    let sig_now = hash_fst_dirs scan_dirs entries in
    match !cached_graph with
    | Some (s_prev, tbl) when Digest.equal s_prev sig_now -> tbl
    | _ ->
      let tbl : (string, string * string list) Hashtbl.t = Hashtbl.create 64 in
      let pairs = dep_full_many ~env ~fstar ~includes ~cache_dir:cache_norm ~flags:full_flags entries in
      List.iter (fun (target, deps) ->
        if String.ends_with ~suffix:".checked" target && is_project_target target then begin
          let srcs, dep_checked =
            List.partition (fun d ->
              String.ends_with ~suffix:".fst" d || String.ends_with ~suffix:".fsti" d
            ) deps
          in
          match srcs with
          | src :: _ ->
            if not (Hashtbl.mem tbl target) then
              Hashtbl.replace tbl target (src, dep_checked)
          | [] -> ()
        end
      ) pairs;
      cached_graph := Some (sig_now, tbl);
      tbl
  in
  let perma_src_sig ~fsti_opt src =
    let b = Digest.Builder.create "FSTAR_PERMA_SRC_V2" in
    Digest.Builder.add_str b (Filename.basename src);
    Digest.Builder.add_digest b (Digest.file src);
    (match fsti_opt with
    | Some p when Sys.file_exists p && not (Sys.is_directory p) ->
      Digest.Builder.add_str b (Filename.basename p);
      Digest.Builder.add_digest b (Digest.file p)
    | _ -> ());
    Digest.to_hex (Digest.Builder.finish b)
  in
  let check_with_perma ~deps ~out src =
    ignore (Effects.read_file src);
    let fsti_opt =
      if String.ends_with ~suffix:".fst" src then
        let p = src ^ "i" in
        if Sys.file_exists p && not (Sys.is_directory p) then (ignore (Effects.read_file p); Some p)
        else None
      else None
    in
    let base_dir_opt, dir_opt, pats, refresh = effective_perma () in
    let perma_candidates =
      let base = Filename.basename out in
      match dir_opt, base_dir_opt with
      | Some d1, Some d0 when d1 <> d0 -> [Filename.concat d1 base; Filename.concat d0 base]
      | Some d, _ | None, Some d -> [Filename.concat d base]
      | None, None -> []
    in
    let existing_perma = List.find_opt (fun p -> Sys.file_exists p && not (Sys.is_directory p)) perma_candidates in
    match base_dir_opt with
    | Some _ when pats <> [] && matches_perma pats src out ->
      let expected_sig = perma_src_sig ~fsti_opt src in
      let sig_matches, perma_file =
        match existing_perma with
        | Some pf when not refresh ->
          let sig_file = pf ^ ".sig" in
          if Sys.file_exists sig_file then
            let ok =
              try String.trim (In_channel.with_open_bin sig_file In_channel.input_all) = expected_sig
              with _ -> false
            in
            (ok, pf)
          else begin
            (* Pre-existing perma file without .sig: adopt and preserve it *)
            write_file_atomic ~dst:sig_file (expected_sig ^ "\n");
            (true, pf)
          end
        | _ -> (false, "")
      in
      if sig_matches then begin
        ensure_file_copied ~src:perma_file ~dst:out;
        let cutoff = Option.map Digest.file fsti_opt in
        Artifact.of_file ?cutoff out
      end else begin
        let art =
          check ~env ~fstar ~includes ~cache_dir:cache_norm ?warn_error ~flags:full_flags
            ~mem_hint_kb ~deps ~out src
        in
        let target_dir = match dir_opt with Some d -> d | None -> Option.get base_dir_opt in
        let dst_perma = Filename.concat target_dir (Filename.basename out) in
        ensure_file_copied ~src:art.path ~dst:dst_perma;
        write_file_atomic ~dst:(dst_perma ^ ".sig") (expected_sig ^ "\n");
        art
      end
    | _ ->
      check ~env ~fstar ~includes ~cache_dir:cache_norm ?warn_error ~flags:full_flags
        ~mem_hint_kb ~deps ~out src
  in
  let checked_prefix = rule_prefix ^ "checked:" in
  Sched.add_matcher reg (fun key ->
    if String.starts_with ~prefix:checked_prefix key then
      let target =
        String.sub key (String.length checked_prefix) (String.length key - String.length checked_prefix)
      in
      Some (fun () ->
        let graph = get_graph () in
        match Hashtbl.find_opt graph target with
        | None ->
          if Sys.file_exists target then Artifact.of_file target
          else failwith ("Fstar.register_tree: unknown target " ^ target)
        | Some (src, dep_checked) ->
          let local_deps, ext_deps = List.partition (Hashtbl.mem graph) dep_checked in
          let dep_arts =
            Effects.par_map (fun d -> Effects.need_cutoff (checked_prefix ^ d)) local_deps
          in
          let ext_arts =
            List.filter_map (fun d ->
              if Sys.file_exists d then Some (Artifact.of_file d) else None
            ) ext_deps
          in
          check_with_perma ~deps:(dep_arts @ ext_arts) ~out:target src)
    else if String.starts_with ~prefix:rule_prefix key then
      let entry =
        String.sub key (String.length rule_prefix) (String.length key - String.length rule_prefix)
      in
      Some (fun () ->
        let graph = get_graph () in
        let base = Filename.basename entry ^ ".checked" in
        let target_opt =
          Hashtbl.fold (fun tgt (src, _) acc ->
            match acc with
            | Some _ -> acc
            | None ->
              if src = entry || Filename.basename tgt = base then Some tgt else None
          ) graph None
        in
        match target_opt with
        | Some tgt -> Effects.need (checked_prefix ^ tgt)
        | None ->
          let out = Filename.concat cache_norm base in
          check_with_perma ~deps:[] ~out entry)
    else None)

let extract_ocaml
    ?(env = Env.current ())
    ?(fstar = "fstar.exe")
    ?(includes = [])
    ?(cache_dir = ".cache")
    ?warn_error
    ?(flags = [])
    ?(inputs = [])
    ?(entries = [])
    ?out_file
    ~out_dir
    entry
  =
  ignore (Effects.read_file entry);
  List.iter (fun e -> ignore (Effects.read_file e)) entries;
  ensure_dir out_dir;
  let warn_flags = match warn_error with Some w -> ["--warn_error"; w] | None -> [] in
  let has_checked_inputs =
    List.exists (fun (a : Artifact.t) -> Filename.check_suffix a.path ".checked") inputs
  in
  let already_flags =
    if has_checked_inputs && not (List.mem "--already_cached" flags) then
      ["--already_cached"; "*"]
    else []
  in
  let args =
    ["--codegen"; "OCaml"; "--odir"; out_dir; "--cache_dir"; cache_dir]
    @ already_flags @ warn_flags @ inc_flags includes @ flags @ [entry]
  in
  let all_inputs = (Artifact.of_file entry :: List.map Artifact.of_file entries) @ inputs in
  let outputs =
    match out_file with
    | Some f -> [Filename.concat out_dir f]
    | None -> [out_dir]
  in
  List.hd (Effects.exec ~tag:"fstar-ocaml" ~env ~inputs:all_inputs ~outputs fstar args)

let extract_krml
    ?(env = Env.current ())
    ?(fstar = "fstar.exe")
    ?(includes = [])
    ?(cache_dir = ".cache")
    ?warn_error
    ?(flags = [])
    ?(inputs = [])
    ?out_file
    ~out_dir
    entry
  =
  ignore (Effects.read_file entry);
  ensure_dir out_dir;
  let warn_flags = match warn_error with Some w -> ["--warn_error"; w] | None -> [] in
  let has_checked_inputs =
    List.exists (fun (a : Artifact.t) -> Filename.check_suffix a.path ".checked") inputs
  in
  let already_flags =
    if has_checked_inputs && not (List.mem "--already_cached" flags) then
      ["--already_cached"; "*"]
    else []
  in
  let args =
    ["--codegen"; "KrmlC"; "--odir"; out_dir; "--cache_dir"; cache_dir]
    @ already_flags @ warn_flags @ inc_flags includes @ flags @ [entry]
  in
  let outputs =
    match out_file with
    | Some f -> [Filename.concat out_dir f]
    | None -> [out_dir]
  in
  List.hd (Effects.exec ~tag:"fstar-krml" ~env ~inputs:(Artifact.of_file entry :: inputs) ~outputs fstar args)

let krml_emit_c
    ?(env = Env.current ())
    ?(krml = "krml")
    ?(flags = [])
    ?filter_out
    ?(inputs = [])
    ~out_dir
    (krml_art : Artifact.t)
  =
  Fs.mkdir_p out_dir;
  let args = flags @ ["-skip-compilation"; "-tmpdir"; out_dir; krml_art.path] in
  Effects.exec1 ~tag:"krml" ~env ?filter_out ~inputs:(krml_art :: inputs) ~out:out_dir krml args

let krml_include_dirs ?(env = Env.current ()) ?(krml = "krml") () =
  let tool_sig = tool_fingerprint env krml in
  let raw =
    Effects.oracle ~persist:true ~id:"fstar.krml_include_dirs"
      ~input:(krml ^ "\000" ^ tool_sig) (fun () ->
        let inc = String.trim (Env.run_capture ~env krml ["-locate-include"]) in
        let lib = String.trim (Env.run_capture ~env krml ["-locate-krmllib"]) in
        let minimal = Filename.concat lib "dist/minimal" in
        String.concat "\000" [inc; minimal])
  in
  String.split_on_char '\000' raw
  |> List.filter (fun d -> d <> "")

let extract_c
    ?(env = Env.current ())
    ?(fstar = "fstar.exe")
    ?(krml = "krml")
    ?(includes = [])
    ?(cache_dir = ".cache")
    ?warn_error
    ?(flags = [])
    ?(krml_flags = [])
    ?(filter_out = suppress_krml_warnings)
    ?(inputs = [])
    ?(out_file = "out.krml")
    ~out_dir
    entry
  =
  let krml_art =
    extract_krml ~env ~fstar ~includes ~cache_dir ?warn_error ~flags ~inputs ~out_dir ~out_file entry
  in
  krml_emit_c ~env ~krml ~flags:krml_flags ~filter_out ~out_dir krml_art

let runtime_app_dir ?(env = Env.current ()) ?(fstar = "fstar.exe") () =
  let path_val = Option.value (Env.get "PATH" env) ~default:"" in
  Effects.oracle ~persist:true ~id:"fstar.runtime_app_dir" ~input:(fstar ^ "\000" ^ path_val) (fun () ->
    let exe =
      String.trim (Env.run_capture ~env "sh" ["-c"; "readlink -f \"$(command -v " ^ Filename.quote fstar ^ ")\""])
    in
    let root = Filename.dirname (Filename.dirname exe) in
    Filename.concat root "lib/fstar/lib/app")

let locate_lib ?(env = Env.current ()) ?(fstar = "fstar.exe") () =
  let tool_sig = tool_fingerprint env fstar in
  Effects.oracle ~persist:true ~id:"fstar.locate_lib" ~input:(fstar ^ "\000" ^ tool_sig) (fun () ->
    String.trim (Env.run_capture ~env fstar ["--locate_lib"]))

let locate_file ?(env = Env.current ()) ?(fstar = "fstar.exe") ?(includes = []) ?(flags = []) filename =
  let tool_sig = tool_fingerprint env fstar in
  let tree_sig_raw =
    Effects.oracle ~persist:false ~id:"fstar.locate_dir_sig"
      ~input:(String.concat "\000" includes) (fun () ->
        Digest.to_raw_bytes (hash_fst_dirs includes []))
  in
  let input =
    String.concat "\000" ([tool_sig; tree_sig_raw; filename] @ includes @ flags)
  in
  let raw =
    Effects.oracle ~persist:true ~id:"fstar.locate_file" ~input (fun () ->
      try
        String.trim (Env.run_capture ~env fstar (inc_flags includes @ flags @ ["--locate_file"; filename]))
      with Failure _ -> "")
  in
  if raw = "" then None else Some raw

let list_ml_sorted dir =
  if Sys.file_exists dir && Sys.is_directory dir then
    Sys.readdir dir
    |> Array.to_list
    |> List.filter (String.ends_with ~suffix:".ml")
    |> List.sort String.compare
    |> List.map (Filename.concat dir)
  else []

let build_app_runtime
    ?(env = Env.current ())
    ?(fstar = "fstar.exe")
    ?(packages = ["batteries"; "zarith"; "ppx_deriving.show"; "ppx_deriving_yojson"; "stdint"; "yojson"])
    ?(out_dir = "dist/fstar-runtime")
    ()
  =
  let app_root = runtime_app_dir ~env ~fstar () in
  let ints_dir = Filename.concat app_root "ints" in
  let floats_dir = Filename.concat app_root "floats" in
  let head = [
    "Prims.ml";
    "FStar_Pervasives_Native.ml";
    "FStar_Pervasives.ml";
    "FStar_All.ml";
    "FStar_List_Tot_Base.ml";
    "FStar_List.ml";
    "FStar_UInt8.ml";
  ] |> List.map (Filename.concat app_root) in
  let ordered_ints = [
    "FStar_UInt16.ml"; "FStar_UInt32.ml"; "FStar_UInt64.ml";
    "FStar_Int8.ml"; "FStar_Int16.ml"; "FStar_Int32.ml"; "FStar_Int64.ml";
  ] |> List.map (Filename.concat ints_dir) in
  let extra_ints =
    list_ml_sorted ints_dir
    |> List.filter (fun p -> not (List.mem p ordered_ints))
  in
  let floats = list_ml_sorted floats_dir in
  let tail = [ Filename.concat app_root "FStar_SizeT.ml" ] in
  let all_sources =
    (head @ ordered_ints @ extra_ints @ floats @ tail)
    |> List.filter Sys.file_exists
  in
  let includes =
    [out_dir; app_root; ints_dir; floats_dir]
    |> List.filter (fun d -> d = out_dir || Sys.file_exists d)
  in
  let mod_of_src s = String.capitalize_ascii (Filename.chop_extension (Filename.basename s)) in
  let mod_to_src = Hashtbl.create 32 in
  List.iter (fun src -> Hashtbl.replace mod_to_src (mod_of_src src) src) all_sources;
  let dep_pairs = Ocaml.dep_scan ~env all_sources in
  let src_deps = Hashtbl.create 32 in
  List.iter (fun (src, mods) ->
    let self_m = mod_of_src src in
    let local =
      List.filter_map (fun m ->
        if m = self_m then None else Hashtbl.find_opt mod_to_src m
      ) mods
    in
    Hashtbl.replace src_deps src local
  ) dep_pairs;
  let built : (string, Artifact.t) Hashtbl.t = Hashtbl.create 32 in
  let rec run_waves rem =
    if rem <> [] then begin
      let ready_now, later =
        List.partition (fun src ->
          let deps = Option.value (Hashtbl.find_opt src_deps src) ~default:[] in
          List.for_all (Hashtbl.mem built) deps
        ) rem
      in
      let batch = if ready_now <> [] then ready_now else [List.hd rem] in
      let next_rem = if ready_now <> [] then later else List.tl rem in
      let arts =
        Effects.par_map (fun src ->
          let deps = Option.value (Hashtbl.find_opt src_deps src) ~default:[] in
          let dep_arts = List.filter_map (Hashtbl.find_opt built) deps in
          let stem = Filename.chop_extension (Filename.basename src) in
          let out = Filename.concat out_dir (stem ^ ".cmx") in
          (src, Ocaml.compile_opt ~env ~packages ~includes ~inputs:dep_arts ~out src)
        ) batch
      in
      List.iter (fun (src, art) -> Hashtbl.replace built src art) arts;
      run_waves next_rem
    end
  in
  run_waves all_sources;
  List.map (Hashtbl.find built) all_sources

let parse_query_stats text : Trace.query_stat list =
  let find_sub s sub =
    let slen = String.length s and sublen = String.length sub in
    if sublen = 0 then Some 0
    else if sublen > slen then None
    else
      let rec check i =
        if i + sublen > slen then None
        else if String.sub s i sublen = sub then Some i
        else check (i + 1)
      in
      check 0
  in
  let has_sub s sub = Option.is_some (find_sub s sub) in
  let strip_punct s =
    let n = String.length s in
    let start = ref 0 in
    let stop = ref n in
    while !start < !stop && (s.[!start] = '(' || s.[!start] = ',') do incr start done;
    while !stop > !start && (s.[!stop - 1] = ')' || s.[!stop - 1] = ',' || s.[!stop - 1] = ':') do decr stop done;
    String.sub s !start (!stop - !start)
  in
  let split_ws s =
    String.split_on_char ' ' s
    |> List.concat_map (String.split_on_char '\t')
    |> List.filter (fun w -> w <> "")
  in
  let parse_line line =
    let t = String.trim line in
    if t = "" then None
    else
      let target =
        match find_sub t "Query-stats " with
        | Some i -> String.sub t (i + 12) (String.length t - i - 12)
        | None ->
          if has_sub t "milliseconds" || has_sub t " ms" then t else ""
      in
      if target = "" then None
      else
        match String.index_opt target '(', String.index_opt target ')' with
        | Some i0, Some i1 when i1 > i0 ->
          let inside = String.sub target (i0 + 1) (i1 - i0 - 1) in
          (match String.rindex_opt inside ',' with
          | None -> None
          | Some comma ->
            let q_name = String.trim (String.sub inside 0 comma) in
            let idx_str = String.trim (String.sub inside (comma + 1) (String.length inside - comma - 1)) in
            (match int_of_string_opt idx_str with
            | None -> None
            | Some outer_idx ->
              let rest = String.sub target (i1 + 1) (String.length target - i1 - 1) in
              let words = split_ws rest in
              let ms_opt = ref None in
              let goal_idx = ref None in
              let fuel = ref 0 in
              let ifuel = ref 0 in
              let rlimit = ref 0 in
              let used_rlimit_milli = ref 0 in
              let rec scan prev = function
                | [] -> ()
                | w :: tl ->
                  let clean = strip_punct w in
                  (if clean = "seconds" then
                    match float_of_string_opt (strip_punct prev) with
                    | Some sec -> ms_opt := Some (int_of_float (Float.round (sec *. 1000.0)))
                    | None -> ()
                  else if clean = "milliseconds" || clean = "ms" then
                    match int_of_string_opt (strip_punct prev) with
                    | Some n -> ms_opt := Some n
                    | None -> ()
                  else if strip_punct prev = "goal" then
                    (match int_of_string_opt clean with Some g -> goal_idx := Some g | None -> ())
                  else if clean = "fuel" then
                    (match tl with v :: _ -> (match int_of_string_opt (strip_punct v) with Some n -> fuel := n | None -> ()) | [] -> ())
                  else if clean = "ifuel" then
                    (match tl with v :: _ -> (match int_of_string_opt (strip_punct v) with Some n -> ifuel := n | None -> ()) | [] -> ())
                  else if clean = "rlimit" && strip_punct prev = "used" then
                    (match tl with v :: _ -> (match float_of_string_opt (strip_punct v) with Some u -> used_rlimit_milli := int_of_float (Float.round (u *. 1000.0)) | None -> ()) | [] -> ())
                  else if clean = "rlimit" then
                    (match tl with v :: _ -> (match int_of_string_opt (strip_punct v) with Some n -> rlimit := n | None -> ()) | [] -> ()));
                  scan w tl
              in
              scan "" words;
              (match !ms_opt with
              | None -> None
              | Some q_ms ->
                let q_index =
                  match !goal_idx with
                  | Some g -> if outer_idx > 1 then (outer_idx * 100) + g else g
                  | None -> outer_idx
                in
                let q_status =
                  if has_sub rest "failed" then "fail"
                  else if has_sub rest "cached" then "cached"
                  else "ok"
                in
                let q_used_hints = has_sub rest "used_hints" || has_sub rest "with hints" in
                Some { Trace.q_name; q_index; q_status; q_ms; q_fuel = !fuel; q_ifuel = !ifuel; q_rlimit = !rlimit; q_used_hints; q_used_rlimit_milli = !used_rlimit_milli })))
        | _ -> None
  in
  String.split_on_char '\n' text |> List.filter_map parse_line

let collect_failing_smt2 ~state_dir ~cwd_opt ~since_time =
  let scan_dir = Option.value cwd_opt ~default:"." in
  let dest_dir = Filename.concat state_dir "failures" in
  let saved = ref [] in
  (try
    let entries = Sys.readdir scan_dir |> Array.to_list |> List.sort String.compare in
    List.iter (fun name ->
      if String.starts_with ~prefix:"failedQueries" name
         && String.ends_with ~suffix:".smt2" name
      then begin
        let src = Filename.concat scan_dir name in
        try
          let st = Unix.stat src in
          if st.Unix.st_kind = Unix.S_REG && st.Unix.st_mtime >= since_time -. 1.0 then begin
            ensure_dir dest_dir;
            let dst = Filename.concat dest_dir name in
            (try Unix.unlink dst with Unix.Unix_error _ -> ());
            (try Unix.rename src dst
             with Unix.Unix_error _ ->
               let data = In_channel.with_open_bin src In_channel.input_all in
               Out_channel.with_open_bin dst (fun oc -> output_string oc data);
               (try Unix.unlink src with Unix.Unix_error _ -> ()));
            saved := dst :: !saved
          end
        with Unix.Unix_error _ -> ()
      end
    ) entries
  with _ -> ());
  List.rev !saved

type query_entry = {
  q_module : string;
  q_rule_key : string;
  q_stat : Trace.query_stat;
  q_base_ms : int option;
  q_pct_ms : float option;
}

type queries_report = {
  target : string;
  total_queries : int;
  total_z3_ms : int;
  queries : query_entry list;
  has_baseline : bool;
}

let query_rlimit_ratio (q : Trace.query_stat) =
  if q.q_used_rlimit_milli > 0 && q.q_rlimit > 0 then
    float_of_int q.q_used_rlimit_milli /. (float_of_int q.q_rlimit *. 1000.0)
  else 0.0

let rule_child_keys (r : Trace.rule_record) =
  List.filter_map (function
    | Trace.Obs_need { key; _ } | Trace.Obs_need_cutoff { key; _ } -> Some key
    | _ -> None
  ) r.deps

let perf_queries ?(state_dir = ".ravel") ?filter ?(sort = `Time) target =
  let trace = Trace.load_readonly state_dir in
  let base_opt = Trace.load_baseline state_dir in
  let seen = Hashtbl.create 64 in
  let rules = ref [] in
  let rec collect stack key =
    if List.mem key stack || Hashtbl.mem seen key then ()
    else begin
      Hashtbl.replace seen key ();
      match Trace.find_rule trace key with
      | None -> ()
      | Some r ->
        rules := r :: !rules;
        List.iter (collect (key :: stack)) (rule_child_keys r)
    end
  in
  collect [] target;
  if !rules = [] then
    rules := Trace.all_rules trace;
  let base_queries_for_rule rule_key =
    match base_opt with
    | None -> Hashtbl.create 0
    | Some base ->
      let tbl = Hashtbl.create 32 in
      (match Trace.find_rule base rule_key with
      | None -> ()
      | Some br ->
        List.iter (function
          | Trace.Obs_exec { exec_key; _ } ->
            List.iter (fun (q : Trace.query_stat) ->
              Hashtbl.replace tbl (q.q_name, q.q_index) q.q_ms
            ) (Trace.find_queries base exec_key)
          | _ -> ()
        ) br.deps);
      tbl
  in
  let pretty_mod k =
    if String.starts_with ~prefix:"fstar:checked:" k then
      Filename.basename (String.sub k 14 (String.length k - 14))
    else k
  in
  let filter_lc = Option.map String.lowercase_ascii filter in
  let all_entries = ref [] in
  let total_z3_ms = ref 0 in
  let total_queries = ref 0 in
  List.iter (fun (r : Trace.rule_record) ->
    let base_tbl = base_queries_for_rule r.rule_key in
    let mod_name = pretty_mod r.rule_key in
    List.iter (function
      | Trace.Obs_exec { exec_key; _ } ->
        List.iter (fun (q : Trace.query_stat) ->
          let match_filter =
            match filter_lc with
            | None -> true
            | Some flt ->
              Driver.contains_sub (String.lowercase_ascii r.rule_key) flt
              || Driver.contains_sub (String.lowercase_ascii q.q_name) flt
          in
          if match_filter then begin
            incr total_queries;
            total_z3_ms := !total_z3_ms + q.q_ms;
            let q_base_ms = Hashtbl.find_opt base_tbl (q.q_name, q.q_index) in
            let q_pct_ms =
              match q_base_ms with
              | Some b when b >= 20 ->
                Some ((float_of_int (q.q_ms - b) /. float_of_int b) *. 100.0)
              | _ -> None
            in
            all_entries := {
              q_module = mod_name;
              q_rule_key = r.rule_key;
              q_stat = q;
              q_base_ms;
              q_pct_ms;
            } :: !all_entries
          end
        ) (Trace.find_queries trace exec_key)
      | _ -> ()
    ) r.deps
  ) !rules;
  let sorted =
    match sort with
    | `Time -> List.sort (fun a b -> compare (b.q_stat.q_ms, query_rlimit_ratio b.q_stat) (a.q_stat.q_ms, query_rlimit_ratio a.q_stat)) !all_entries
    | `Rlimit -> List.sort (fun a b -> compare (query_rlimit_ratio b.q_stat, b.q_stat.q_ms) (query_rlimit_ratio a.q_stat, a.q_stat.q_ms)) !all_entries
  in
  {
    target;
    total_queries = !total_queries;
    total_z3_ms = !total_z3_ms;
    queries = sorted;
    has_baseline = Option.is_some base_opt;
  }

type decl_timing = {
  decl_name : string;
  decl_ms : int;
}

type phase_stat = {
  phase_key : string;
  phase_calls : int;
  phase_tree_ms : int;
  phase_point_ms : int;
  phase_exn_ms : int;
}

type profile_report = {
  prof_file : string;
  prof_total_ms : int;
  decls : decl_timing list;
  phases : phase_stat list;
}

let find_sub_opt s sub =
  let slen = String.length s and sublen = String.length sub in
  if sublen = 0 then Some 0
  else if sublen > slen then None
  else
    let rec check i =
      if i + sublen > slen then None
      else if String.sub s i sublen = sub then Some i
      else check (i + 1)
    in
    check 0

let parse_timing text =
  let agg : (string, int) Hashtbl.t = Hashtbl.create 64 in
  let order = ref [] in
  String.split_on_char '\n' text
  |> List.iter (fun line ->
    let t = String.trim line in
    match find_sub_opt t ", profiled " with
    | None -> ()
    | Some i ->
      let decl_name = String.trim (String.sub t 0 i) in
      (match String.rindex_opt t ':' with
      | None -> ()
      | Some colon when colon > i ->
        let rhs = String.trim (String.sub t (colon + 1) (String.length t - colon - 1)) in
        let words =
          String.split_on_char ' ' rhs
          |> List.filter (fun w -> w <> "")
        in
        (match words with
        | [ms_s; "ms"] ->
          (match int_of_string_opt ms_s with
          | Some ms ->
            if not (Hashtbl.mem agg decl_name) then order := decl_name :: !order;
            let prev = Option.value (Hashtbl.find_opt agg decl_name) ~default:0 in
            Hashtbl.replace agg decl_name (prev + ms)
          | None -> ())
        | _ -> ())
      | _ -> ()));
  List.rev !order
  |> List.map (fun decl_name -> { decl_name; decl_ms = Hashtbl.find agg decl_name })
  |> List.sort (fun a b -> compare b.decl_ms a.decl_ms)

let parse_stats text =
  let in_stats = ref false in
  let out = ref [] in
  String.split_on_char '\n' text
  |> List.iter (fun line ->
    let t = String.trim line in
    if t = "Stats:" then in_stats := true
    else if !in_stats then begin
      let words =
        String.split_on_char ' ' t
        |> List.concat_map (String.split_on_char '\t')
        |> List.filter (fun w -> w <> "")
      in
      match words with
      | ["key"; "calls"; "tree"; "point"; "exn"] -> ()
      | [phase_key; calls_s; tree_s; "ms"; point_s; "ms"; exn_s; "ms"] ->
        (match
           int_of_string_opt calls_s,
           int_of_string_opt tree_s,
           int_of_string_opt point_s,
           int_of_string_opt exn_s
         with
         | Some phase_calls, Some phase_tree_ms, Some phase_point_ms, Some phase_exn_ms ->
           out := { phase_key; phase_calls; phase_tree_ms; phase_point_ms; phase_exn_ms } :: !out
         | _ -> ())
      | [] -> ()
      | _ -> in_stats := false
    end);
  List.rev !out
  |> List.sort (fun a b -> compare b.phase_tree_ms a.phase_tree_ms)

let profile ?(config = Sched.default_config ()) ?on_event reg ~target ~query =
  let specs = Handlers.dry_run reg target in
  let q_lc = String.lowercase_ascii query in
  let fstar_specs = List.filter (fun (s : Effects.exec_spec) -> s.tag = "fstar") specs in
  let find_fst_arg args =
    List.find_opt (fun a -> String.ends_with ~suffix:".fst" a || String.ends_with ~suffix:".fsti" a) args
  in
  let matched =
    List.find_opt (fun (s : Effects.exec_spec) ->
      let src_match =
        match find_fst_arg s.args with
        | Some p -> Driver.contains_sub (String.lowercase_ascii p) q_lc
        | None -> false
      in
      let out_match =
        List.exists (fun o -> Driver.contains_sub (String.lowercase_ascii o) q_lc) s.outputs
      in
      src_match || out_match
    ) fstar_specs
  in
  let spec =
    match matched with
    | Some s -> s
    | None -> failwith (Printf.sprintf "no F* module matching %S in target %S" query target)
  in
  let prof_file = Option.value (find_fst_arg spec.args) ~default:query in
  let missing_inputs =
    List.exists (fun (a : Artifact.t) -> not (Sys.file_exists a.path)) spec.inputs
  in
  if missing_inputs then
    ignore (Sched.run ~config ?on_event reg target);
  let rec strip_flags acc = function
    | [] -> List.rev acc
    | ("-c" | "--cache_checked_modules" | "--query_stats" | "-f" | "--force" | "--timing") :: rest ->
      strip_flags acc rest
    | ("-o" | "--output_to" | "--stats") :: _ :: rest ->
      strip_flags acc rest
    | x :: rest -> strip_flags (x :: acc) rest
  in
  let clean_args = strip_flags [] spec.args in
  let prof_args = ["-f"; "--timing"; "--stats"; "true"] @ clean_args in
  let t0 = Unix.gettimeofday () in
  let h = Proc.spawn ~prog:spec.prog ~args:prof_args ~env:spec.env ?cwd:spec.cwd () in
  let rec wait_done () =
    match Proc.poll h with
    | Some info -> info
    | None -> Unix.sleepf 0.01; wait_done ()
  in
  let info = wait_done () in
  let dt_ms = int_of_float ((Unix.gettimeofday () -. t0) *. 1000.0) in
  let combined =
    match info with
    | Proc.Exited { code = 0; stdout; stderr; _ } -> stdout ^ "\n" ^ stderr
    | Proc.Exited { code; stdout; stderr; _ } ->
      failwith (Printf.sprintf "fstar profile failed (exit %d): %s" code (if stderr <> "" then stderr else stdout))
    | Proc.Signaled { signal; stderr; _ } ->
      failwith (Printf.sprintf "fstar profile killed by signal %d: %s" signal stderr)
  in
  {
    prof_file;
    prof_total_ms = dt_ms;
    decls = parse_timing combined;
    phases = parse_stats combined;
  }

type quake_run = {
  q_seed : int;
  q_passed : bool;
  q_exit_code : int;
  q_duration_ms : int;
  q_peak_rss_kb : int;
  q_max_rlimit_pct : float;
  q_z3_ms : int;
  q_error : string;
}

type quake_report = {
  quake_file : string;
  quake_runs : quake_run list;
  quake_passed : int;
  quake_total : int;
  quake_wall_ms : int;
}

let extract_json_str_field line key =
  let pat = "\"" ^ key ^ "\":\"" in
  let slen = String.length line and plen = String.length pat in
  let rec find i =
    if i + plen > slen then None
    else if String.sub line i plen = pat then Some (i + plen)
    else find (i + 1)
  in
  match find 0 with
  | None -> None
  | Some start ->
    let buf = Buffer.create 64 in
    let rec loop j =
      if j >= slen then None
      else if line.[j] = '"' then Some (Buffer.contents buf)
      else if line.[j] = '\\' && j + 1 < slen then begin
        let c = line.[j + 1] in
        Buffer.add_char buf (match c with 'n' -> '\n' | 't' -> '\t' | _ -> c);
        loop (j + 2)
      end else begin
        Buffer.add_char buf line.[j];
        loop (j + 1)
      end
    in
    loop start

let quake
    ?(config = Sched.default_config ())
    ?(runs = 6)
    ?(start_seed = 1)
    ?on_event
    ?on_run
    reg
    ~target
    ~query
  =
  let runs = max 1 runs in
  let specs = Handlers.dry_run reg target in
  let q_lc = String.lowercase_ascii query in
  let fstar_specs = List.filter (fun (s : Effects.exec_spec) -> s.tag = "fstar") specs in
  let find_fst_arg args =
    List.find_opt (fun a -> String.ends_with ~suffix:".fst" a || String.ends_with ~suffix:".fsti" a) args
  in
  let spec =
    match
      List.find_opt (fun (s : Effects.exec_spec) ->
        let src_match =
          match find_fst_arg s.args with
          | Some p -> Driver.contains_sub (String.lowercase_ascii p) q_lc
          | None -> false
        in
        let out_match =
          List.exists (fun o -> Driver.contains_sub (String.lowercase_ascii o) q_lc) s.outputs
        in
        src_match || out_match
      ) fstar_specs
    with
    | Some s -> s
    | None -> failwith (Printf.sprintf "no F* module matching %S in target %S" query target)
  in
  let quake_file = Option.value (find_fst_arg spec.args) ~default:query in
  let missing_inputs =
    List.exists (fun (a : Artifact.t) -> not (Sys.file_exists a.path)) spec.inputs
  in
  if missing_inputs then
    ignore (Sched.run ~config ?on_event reg target);
  let rec strip_flags acc = function
    | [] -> List.rev acc
    | ("-c" | "--cache_checked_modules" | "--query_stats" | "-f" | "--force" | "--z3refresh") :: rest ->
      strip_flags acc rest
    | ("-o" | "--output_to" | "--message_format" | "--z3seed" | "--quake") :: _ :: rest ->
      strip_flags acc rest
    | x :: rest -> strip_flags (x :: acc) rest
  in
  let clean_args = strip_flags [] spec.args in
  let tr_ro = Trace.load_readonly config.state_dir in
  let predicted_kb =
    match Trace.find_slot_rss tr_ro ~tag:spec.tag ~outputs:spec.outputs with
    | Some r -> r
    | None -> Option.value spec.mem_hint_kb ~default:128_000
  in
  let seeds = List.init runs (fun i -> start_seed + i) in
  let pending = ref seeds in
  let active : (int * float * Proc.handle) list ref = ref [] in
  let results : quake_run list ref = ref [] in
  let t_wall0 = Unix.gettimeofday () in
  while !pending <> [] || !active <> [] do
    let rec try_dispatch () =
      match !pending with
      | [] -> ()
      | seed :: rest ->
        let running_count = List.length !active in
        let running_mem = running_count * predicted_kb in
        if running_count = 0
           || Mem.can_dispatch config.mem ~running_count ~running_mem_kb:running_mem ~predicted_kb
        then begin
          pending := rest;
          let args =
            ["-f"; "--z3refresh"; "--z3seed"; string_of_int seed; "--query_stats"; "--message_format"; "json"]
            @ clean_args
          in
          let t0 = Unix.gettimeofday () in
          let h = Proc.spawn ~prog:spec.prog ~args ~env:spec.env ?cwd:spec.cwd () in
          active := (seed, t0, h) :: !active;
          try_dispatch ()
        end
    in
    try_dispatch ();
    let still = ref [] in
    List.iter (fun (seed, t0, h) ->
      match Proc.poll h with
      | None -> still := (seed, t0, h) :: !still
      | Some info ->
        let elapsed_ms = int_of_float ((Unix.gettimeofday () -. t0) *. 1000.0) in
        let q_passed, q_exit_code, q_duration_ms, q_peak_rss_kb, combined =
          match info with
          | Proc.Exited { code; peak_rss_kb; stdout; stderr; _ } ->
            let txt = match stdout, stderr with "", s | s, "" -> s | o, e -> o ^ "\n" ^ e in
            (code = 0, code, elapsed_ms, peak_rss_kb, txt)
          | Proc.Signaled { signal; stderr; _ } ->
            (false, 128 + signal, elapsed_ms, 0, stderr)
        in
        let qs = parse_query_stats combined in
        let q_z3_ms = List.fold_left (fun acc (q : Trace.query_stat) -> acc + q.q_ms) 0 qs in
        let q_max_rlimit_pct =
          List.fold_left (fun acc (q : Trace.query_stat) ->
            max acc (query_rlimit_ratio q *. 100.0)
          ) 0.0 qs
        in
        let q_error =
          if q_passed then ""
          else
            String.split_on_char '\n' combined
            |> List.filter_map (fun l ->
              match extract_json_str_field l "msg" with
              | Some m -> Some m
              | None ->
                let t = String.trim l in
                if t <> "" && (Driver.contains_sub t "Error" || Driver.contains_sub t "failed") then Some t else None)
            |> (fun xs -> if xs <> [] then String.concat "\n" xs else String.trim combined)
        in
        let qr = { q_seed = seed; q_passed; q_exit_code; q_duration_ms; q_peak_rss_kb; q_max_rlimit_pct; q_z3_ms; q_error } in
        results := qr :: !results;
        (match on_run with Some f -> f qr | None -> ())
    ) (List.rev !active);
    active := List.rev !still;
    if !active <> [] then Unix.sleepf 0.01
  done;
  let quake_wall_ms = int_of_float ((Unix.gettimeofday () -. t_wall0) *. 1000.0) in
  let quake_runs = List.sort (fun a b -> compare a.q_seed b.q_seed) !results in
  let quake_passed = List.fold_left (fun acc r -> if r.q_passed then acc + 1 else acc) 0 quake_runs in
  { quake_file; quake_runs; quake_passed; quake_total = runs; quake_wall_ms }

let run_quake_cmd (ctx : Driver.cmd_context) =
  let query, q_target =
    match ctx.targets with
    | [] -> prerr_endline "ravel quake: missing module name (e.g. ravel quake EmitPulse)"; exit 2
    | [q] -> (q, ctx.default_target)
    | q :: t :: _ -> (q, t)
  in
  if ctx.verbosity <> Driver.Quiet then
    Printf.printf "%s %s (%d parallel seeds, --z3refresh)...\n%!"
      (Driver.col_bold "Quaking F* module matching") query ctx.runs;
  let on_run (r : quake_run) =
    if ctx.verbosity <> Driver.Quiet then begin
      let badge = if r.q_passed then Driver.tag_pass else Driver.tag_fail in
      let rss = Driver.fmt_mem_kb r.q_peak_rss_kb in
      let rlim =
        if r.q_max_rlimit_pct > 0.0 then Printf.sprintf " | max rlimit: %.1f%%" r.q_max_rlimit_pct
        else ""
      in
      let err_suffix = if r.q_passed then "" else Printf.sprintf " | exit %d" r.q_exit_code in
      Printf.printf "  %s seed #%-3d  %6.2fs %s%s%s\n%!"
        badge r.q_seed (float_of_int r.q_duration_ms /. 1000.0)
        (Driver.col_dim ("| " ^ rss ^ rlim)) err_suffix ""
    end
  in
  let rep = quake ~config:ctx.config ~runs:ctx.runs ~on_event:ctx.on_event ~on_run ctx.reg ~target:q_target ~query in
  ctx.flush_line_buf ();
  ctx.clear_status ();
  let durs = List.map (fun (r : quake_run) -> r.q_duration_ms) rep.quake_runs in
  let min_ms = List.fold_left min max_int durs in
  let max_ms = List.fold_left max 0 durs in
  let avg_ms = if durs = [] then 0 else List.fold_left ( + ) 0 durs / List.length durs in
  let spread =
    if min_ms > 0 then (float_of_int (max_ms - min_ms) /. float_of_int min_ms) *. 100.0
    else 0.0
  in
  let failed_runs = List.filter (fun (r : quake_run) -> not r.q_passed) rep.quake_runs in
  List.iter (fun (r : quake_run) ->
    if r.q_error <> "" then begin
      Printf.printf "\n  %s seed #%d error:\n" (Driver.col_red "▸") r.q_seed;
      String.split_on_char '\n' r.q_error
      |> List.iter (fun l -> if String.trim l <> "" then Printf.printf "  %s %s\n" (Driver.col_red "│") l)
    end
  ) failed_runs;
  let verdict =
    if rep.quake_passed = rep.quake_total then
      Driver.col_green (Printf.sprintf "STABLE (%d/%d seeds passed)" rep.quake_passed rep.quake_total)
    else
      Driver.col_red (Printf.sprintf "FLAKY (%d/%d seeds passed)" rep.quake_passed rep.quake_total)
  in
  Printf.printf "\n%s %s %s\n%!"
    (Driver.col_bold "Quake verdict:")
    verdict
    (Driver.col_dim (Printf.sprintf "(min %.2fs, avg %.2fs, max %.2fs | spread %.1f%% | %.2fs wall)"
      (float_of_int min_ms /. 1000.0)
      (float_of_int avg_ms /. 1000.0)
      (float_of_int max_ms /. 1000.0)
      spread
      (float_of_int rep.quake_wall_ms /. 1000.0)));
  if rep.quake_passed < rep.quake_total then exit 1

let run_profile_cmd (ctx : Driver.cmd_context) =
  let query, prof_target =
    match ctx.targets with
    | [] -> prerr_endline "ravel profile: missing module name (e.g. ravel profile EmitPulse)"; exit 2
    | [q] -> (q, ctx.default_target)
    | q :: t :: _ -> (q, t)
  in
  if ctx.verbosity <> Driver.Quiet then
    Printf.printf "%s %s (--timing --stats true)...\n%!" (Driver.col_bold "Profiling F* module matching") query;
  let rep = profile ~config:ctx.config ~on_event:ctx.on_event ctx.reg ~target:prof_target ~query in
  ctx.flush_line_buf ();
  ctx.clear_status ();
  let tag_decl = if Driver.use_color then "\x1b[1;36m[DECL]\x1b[0m" else "[DECL]" in
  let tag_phse = if Driver.use_color then "\x1b[1;35m[PHSE]\x1b[0m" else "[PHSE]" in
  let make_bar pct =
    let width = 10 in
    let filled = int_of_float (Float.round (pct /. 100.0 *. float_of_int width)) |> max 0 |> min width in
    let buf = Buffer.create (width * 3) in
    for i = 0 to width - 1 do
      Buffer.add_string buf (if i < filled then "█" else "░")
    done;
    Buffer.contents buf
  in
  Printf.printf "\n%s %s (%.2fs wall)\n"
    (Driver.col_bold "F* profile:") rep.prof_file (float_of_int rep.prof_total_ms /. 1000.0);
  let decl_sum = List.fold_left (fun acc (d : decl_timing) -> acc + d.decl_ms) 0 rep.decls in
  let max_show = if ctx.verbosity = Driver.Verbose then List.length rep.decls else ctx.limit in
  let rec take n acc = function
    | [] -> List.rev acc
    | _ when n <= 0 -> List.rev acc
    | x :: xs -> take (n - 1) (x :: acc) xs
  in
  let shown_decls = take max_show [] rep.decls in
  Printf.printf "\n%s (%d declarations, %.2fs total):\n"
    (Driver.col_bold "Top declarations") (List.length rep.decls) (float_of_int decl_sum /. 1000.0);
  List.iter (fun (d : decl_timing) ->
    let pct = if decl_sum > 0 then (float_of_int d.decl_ms /. float_of_int decl_sum) *. 100.0 else 0.0 in
    Printf.printf "  %s %5.1f%%  %s  %6.3fs  %s\n"
      tag_decl pct (Driver.col_yellow (make_bar pct)) (float_of_int d.decl_ms /. 1000.0) d.decl_name
  ) shown_decls;
  if List.length rep.decls > List.length shown_decls then
    Printf.printf "  %s\n" (Driver.col_dim (Printf.sprintf "... showing top %d of %d (pass -v or --limit N for more)" (List.length shown_decls) (List.length rep.decls)));
  if rep.phases <> [] then begin
    let max_ph = take 10 [] rep.phases in
    Printf.printf "\n%s\n" (Driver.col_bold "Compiler phases:");
    List.iter (fun (p : phase_stat) ->
      Printf.printf "  %s %-24s %7d calls  %s  %6.3fs tree  %s  %6.3fs self\n"
        tag_phse p.phase_key p.phase_calls
        (Driver.col_dim "|") (float_of_int p.phase_tree_ms /. 1000.0)
        (Driver.col_dim "|") (float_of_int p.phase_point_ms /. 1000.0)
    ) max_ph
  end

let run_perf_queries_cmd (ctx : Driver.cmd_context) =
  let t_trace = Trace.load_readonly ctx.state_dir in
  let perf_target, q_filter =
    match ctx.targets with
    | [] -> (ctx.default_target, None)
    | [t] ->
      if t = ctx.default_target then (ctx.default_target, None)
      else if Option.is_some (Trace.find_rule t_trace t) || Option.is_some (Sched.resolve_rule_opt ctx.reg t) then (t, None)
      else (ctx.default_target, Some t)
    | t :: f :: _ -> (t, Some f)
  in
  let sort = if ctx.brittle_mode then `Rlimit else `Time in
  let qrep = perf_queries ~state_dir:ctx.state_dir ?filter:q_filter ~sort perf_target in
  if qrep.total_queries = 0 then begin
    let extra = match q_filter with Some f -> Printf.sprintf " matching %S" f | None -> "" in
    Printf.printf "No F* query stats recorded for %S%s. Rebuild with updated Ravel to populate.\n" perf_target extra
  end else begin
    let tag_smt = if Driver.use_color then "\x1b[1;35m[SMT ]\x1b[0m" else "[SMT ]" in
    let make_bar pct =
      let width = 10 in
      let filled = int_of_float (Float.round (pct /. 100.0 *. float_of_int width)) |> max 0 |> min width in
      let buf = Buffer.create (width * 3) in
      for i = 0 to width - 1 do
        Buffer.add_string buf (if i < filled then "█" else "░")
      done;
      Buffer.contents buf
    in
    let max_show = if ctx.verbosity = Driver.Verbose then qrep.total_queries else ctx.limit in
    let shown =
      let rec take n acc = function
        | [] -> List.rev acc
        | _ when n <= 0 -> List.rev acc
        | x :: xs -> take (n - 1) (x :: acc) xs
      in
      take max_show [] qrep.queries
    in
    Printf.printf "%s %s (%d queries, %.2fs total Z3 time%s)\n\n"
      (Driver.col_bold "Slowest SMT queries:")
      perf_target
      qrep.total_queries
      (float_of_int qrep.total_z3_ms /. 1000.0)
      (match q_filter with Some f -> ", filter: " ^ f | None -> "");
    List.iter (fun (e : query_entry) ->
      let q = e.q_stat in
      let pct =
        if ctx.brittle_mode && q.q_used_rlimit_milli > 0 && q.q_rlimit > 0 then
          (float_of_int q.q_used_rlimit_milli /. (float_of_int q.q_rlimit *. 1000.0)) *. 100.0
        else if qrep.total_z3_ms > 0 then
          (float_of_int q.q_ms /. float_of_int qrep.total_z3_ms) *. 100.0
        else 0.0
      in
      let rlimit_str =
        if q.q_used_rlimit_milli > 0 && q.q_rlimit > 0 then
          let used_f = float_of_int q.q_used_rlimit_milli /. 1000.0 in
          let r_pct = (used_f /. float_of_int q.q_rlimit) *. 100.0 in
          let raw = Printf.sprintf "r:%.2f/%d" used_f q.q_rlimit in
          if r_pct >= 80.0 then Driver.col_red (raw ^ Printf.sprintf " (%.0f%%!)" r_pct)
          else if r_pct >= 50.0 then Driver.col_yellow (raw ^ Printf.sprintf " (%.0f%%)" r_pct)
          else Driver.col_dim raw
        else Driver.col_dim (Printf.sprintf "r:%d" q.q_rlimit)
      in
      let hint_str = if q.q_used_hints then " [" ^ Driver.col_green "hints" ^ "]" else "" in
      let diff_col =
        match e.q_pct_ms with
        | Some p when p >= 20.0 -> " " ^ Driver.col_red (Printf.sprintf "(%+.0f%%)" p)
        | Some p when p <= -20.0 -> " " ^ Driver.col_green (Printf.sprintf "(%.0f%%)" p)
        | _ -> ""
      in
      Printf.printf "  %s %5.1f%%  %s  %6.3fs  %s %s %s  %s (#%d)%s\n"
        tag_smt pct (Driver.col_yellow (make_bar pct))
        (float_of_int q.q_ms /. 1000.0)
        (Driver.col_dim (Printf.sprintf "| f:%d/%d" q.q_fuel q.q_ifuel))
        rlimit_str (Driver.col_dim "|")
        q.q_name q.q_index
        (hint_str ^ diff_col)
    ) shown;
    if qrep.total_queries > List.length shown then
      Printf.printf "\n%s\n" (Driver.col_dim (Printf.sprintf "Showing top %d of %d queries. Pass -v or --limit N to show more." (List.length shown) qrep.total_queries))
  end;
  true


(* --- F* Ariadne JSON & Human Diagnostic Renderer --- *)
type json =
  | JNull
  | JBool of bool
  | JNum of string
  | JStr of string
  | JArr of json list
  | JObj of (string * json) list

let parse_json_opt (text : string) : json option =
  let n = String.length text in
  let pos = ref 0 in
  let skip_ws () =
    while !pos < n && match text.[!pos] with ' ' | '\t' | '\r' | '\n' -> true | _ -> false do
      incr pos
    done
  in
  let parse_string () =
    incr pos;
    let buf = Buffer.create 64 in
    let rec loop () =
      if !pos >= n then failwith "unterminated string";
      let c = text.[!pos] in
      incr pos;
      if c = '"' then Buffer.contents buf
      else if c = '\\' then begin
        if !pos >= n then failwith "bad escape";
        let e = text.[!pos] in
        incr pos;
        (match e with
        | '"' -> Buffer.add_char buf '"'
        | '\\' -> Buffer.add_char buf '\\'
        | '/' -> Buffer.add_char buf '/'
        | 'b' -> Buffer.add_char buf '\b'
        | 'f' -> Buffer.add_char buf '\x0c'
        | 'n' -> Buffer.add_char buf '\n'
        | 'r' -> Buffer.add_char buf '\r'
        | 't' -> Buffer.add_char buf '\t'
        | 'u' when !pos + 4 <= n ->
          let hex = String.sub text !pos 4 in
          pos := !pos + 4;
          (match int_of_string_opt ("0x" ^ hex) with
          | Some cp when cp < 0x80 -> Buffer.add_char buf (Char.chr cp)
          | Some cp when cp < 0x800 ->
            Buffer.add_char buf (Char.chr (0xC0 lor (cp lsr 6)));
            Buffer.add_char buf (Char.chr (0x80 lor (cp land 0x3F)))
          | Some cp ->
            Buffer.add_char buf (Char.chr (0xE0 lor (cp lsr 12)));
            Buffer.add_char buf (Char.chr (0x80 lor ((cp lsr 6) land 0x3F)));
            Buffer.add_char buf (Char.chr (0x80 lor (cp land 0x3F)))
          | None -> ())
        | other -> Buffer.add_char buf other);
        loop ()
      end else begin
        Buffer.add_char buf c;
        loop ()
      end
    in
    loop ()
  in
  let rec parse_val () =
    skip_ws ();
    if !pos >= n then failwith "eof";
    match text.[!pos] with
    | '"' -> JStr (parse_string ())
    | '{' ->
      incr pos;
      skip_ws ();
      if !pos < n && text.[!pos] = '}' then (incr pos; JObj [])
      else
        let rec loop acc =
          skip_ws ();
          if !pos >= n || text.[!pos] <> '"' then failwith "expected key";
          let k = parse_string () in
          skip_ws ();
          if !pos >= n || text.[!pos] <> ':' then failwith "expected :";
          incr pos;
          let v = parse_val () in
          skip_ws ();
          let acc = (k, v) :: acc in
          if !pos < n && text.[!pos] = ',' then (incr pos; loop acc)
          else if !pos < n && text.[!pos] = '}' then (incr pos; JObj (List.rev acc))
          else failwith "expected } or ,"
        in
        loop []
    | '[' ->
      incr pos;
      skip_ws ();
      if !pos < n && text.[!pos] = ']' then (incr pos; JArr [])
      else
        let rec loop acc =
          let v = parse_val () in
          skip_ws ();
          let acc = v :: acc in
          if !pos < n && text.[!pos] = ',' then (incr pos; loop acc)
          else if !pos < n && text.[!pos] = ']' then (incr pos; JArr (List.rev acc))
          else failwith "expected ] or ,"
        in
        loop []
    | 't' when !pos + 4 <= n && String.sub text !pos 4 = "true" -> pos := !pos + 4; JBool true
    | 'f' when !pos + 5 <= n && String.sub text !pos 5 = "false" -> pos := !pos + 5; JBool false
    | 'n' when !pos + 4 <= n && String.sub text !pos 4 = "null" -> pos := !pos + 4; JNull
    | '-' | '0'..'9' ->
      let start = !pos in
      while !pos < n && (match text.[!pos] with '0'..'9' | '-' | '+' | '.' | 'e' | 'E' -> true | _ -> false) do
        incr pos
      done;
      JNum (String.sub text start (!pos - start))
    | _ -> failwith "unexpected json token"
  in
  try
    let v = parse_val () in
    skip_ws ();
    if !pos = n then Some v else None
  with _ -> None

let jget k = function JObj xs -> List.assoc_opt k xs | _ -> None
let jstr = function JStr s -> Some s | _ -> None
let jint = function JNum s -> int_of_string_opt s | _ -> None
let jarr = function JArr xs -> Some xs | _ -> None
let ( >>= ) = Option.bind

type diag_pos = { d_line : int; d_col : int }
type diag_span = { d_file : string; d_start : diag_pos; d_end : diag_pos }
type fstar_diag = {
  diag_level : string;
  diag_num : int option;
  diag_msg : string;
  diag_use : diag_span option;
  diag_def : diag_span option;
  diag_ctx : string list;
}

let parse_span j =
  match jget "file_name" j >>= jstr, jget "start_pos" j, jget "end_pos" j with
  | Some d_file, Some sp, Some ep ->
    (match jget "line" sp >>= jint, jget "col" sp >>= jint,
           jget "line" ep >>= jint, jget "col" ep >>= jint with
    | Some sl, Some sc, Some el, Some ec ->
      Some { d_file; d_start = { d_line = sl; d_col = sc }; d_end = { d_line = el; d_col = ec } }
    | _ -> None)
  | _ -> None

let parse_fstar_json_line line : fstar_diag option =
  let t = String.trim line in
  if String.length t = 0 || t.[0] <> '{' then None
  else
    match parse_json_opt t with
    | None -> None
    | Some j ->
      (match jget "level" j >>= jstr, jget "msg" j >>= jarr with
      | Some diag_level, Some msg_parts ->
        let msgs = List.filter_map jstr msg_parts in
        let diag_msg = String.concat "\n" msgs in
        let diag_num = jget "number" j >>= jint in
        let rng = jget "range" j in
        let diag_use = rng >>= jget "use" >>= parse_span in
        let diag_def = rng >>= jget "def" >>= parse_span in
        let diag_ctx =
          match jget "ctx" j >>= jarr with
          | Some xs -> List.filter_map jstr xs
          | None -> []
        in
        Some { diag_level; diag_num; diag_msg; diag_use; diag_def; diag_ctx }
      | _ -> None)

let parse_fstar_human_header line : (string * int option * string * diag_pos * diag_pos) option =
  let t = String.trim line in
  let parse_with_prefix prefix level =
    if not (String.starts_with ~prefix t) then None
    else
      let rest = String.sub t (String.length prefix) (String.length t - String.length prefix) in
      match Driver.contains_sub rest " at " with
      | false -> None
      | true ->
        let idx = ref 0 in
        while !idx + 4 <= String.length rest && String.sub rest !idx 4 <> " at " do incr idx done;
        let num_s = String.trim (String.sub rest 0 !idx) in
        let loc_s = String.trim (String.sub rest (!idx + 4) (String.length rest - !idx - 4)) in
        let loc_s = if String.ends_with ~suffix:":" loc_s then String.sub loc_s 0 (String.length loc_s - 1) else loc_s in
        match String.rindex_opt loc_s '(' with
        | None -> None
        | Some paren ->
          let file = String.trim (String.sub loc_s 0 paren) in
          let coords = String.sub loc_s (paren + 1) (String.length loc_s - paren - 1) in
          let coords = if String.ends_with ~suffix:")" coords then String.sub coords 0 (String.length coords - 1) else coords in
          (match String.split_on_char '-' coords with
          | [a; b] ->
            (match String.split_on_char ',' a, String.split_on_char ',' b with
            | [l1; c1], [l2; c2] ->
              (match int_of_string_opt l1, int_of_string_opt c1, int_of_string_opt l2, int_of_string_opt c2 with
              | Some sl, Some sc, Some el, Some ec ->
                Some (level, int_of_string_opt num_s, file, { d_line = sl; d_col = sc }, { d_line = el; d_col = ec })
              | _ -> None)
            | _ -> None)
          | _ -> None)
  in
  match parse_with_prefix "* Error " "Error" with
  | Some _ as x -> x
  | None -> parse_with_prefix "* Warning " "Warning"

let parse_fstar_human_lines lines : fstar_diag list =
  let diags = ref [] in
  let cur : (string * int option * string * diag_pos * diag_pos * string list) option ref = ref None in
  let flush_cur () =
    match !cur with
    | None -> ()
    | Some (level, num, file, sp, ep, body) ->
      let span = { d_file = file; d_start = sp; d_end = ep } in
      let msg = String.concat "\n" (List.rev body) |> String.trim in
      diags := { diag_level = level; diag_num = num; diag_msg = msg; diag_use = Some span; diag_def = None; diag_ctx = [] } :: !diags;
      cur := None
  in
  List.iter (fun line ->
    match parse_fstar_human_header line with
    | Some (lvl, num, file, sp, ep) -> flush_cur (); cur := Some (lvl, num, file, sp, ep, [])
    | None ->
      let t = String.trim line in
      (match !cur with
      | Some (lvl, num, file, sp, ep, body) ->
        if t = "" then ()
        else if Driver.contains_sub t "error was reported" || Driver.contains_sub t "errors were reported" then flush_cur ()
        else
          let cleaned = if String.starts_with ~prefix:"- " t then String.sub t 2 (String.length t - 2) else t in
          cur := Some (lvl, num, file, sp, ep, cleaned :: body)
      | None -> ())
  ) lines;
  flush_cur ();
  List.rev !diags

let resolve_diag_file ?(search_paths = []) raw =
  if Sys.file_exists raw && not (Sys.is_directory raw) then Some raw
  else
    let base = Filename.basename raw in
    match List.find_opt (fun p -> (p = raw || Filename.basename p = base) && Sys.file_exists p && not (Sys.is_directory p)) search_paths with
    | Some _ as x -> x
    | None ->
      List.find_map (fun d ->
        let cand = Filename.concat d base in
        if Sys.file_exists cand && not (Sys.is_directory cand) then Some cand else None
      ) search_paths

let split_type_mismatch msg =
  let t = String.trim msg in
  if String.starts_with ~prefix:"Expected expression of type " t then
    let lines = String.split_on_char '\n' t |> List.map String.trim in
    match lines with
    | l1 :: l2 :: l3 :: rest ->
      let exp = String.sub l1 28 (String.length l1 - 28) in
      let expr_s = if String.starts_with ~prefix:"got expression " l2 then Some (String.sub l2 15 (String.length l2 - 15)) else None in
      let got_s = if String.starts_with ~prefix:"of type " l3 then Some (String.sub l3 8 (String.length l3 - 8)) else None in
      (match expr_s, got_s with
      | Some ex, Some gt -> Some ("type mismatch", exp, gt, ex, String.concat "\n" rest)
      | _ -> None)
    | _ -> None
  else None

let render_span_snippet ~is_err ~label ?(search_paths = []) (sp : diag_span) =
  let buf = Buffer.create 256 in
  let accent = if is_err then Driver.col_red else Driver.col_yellow in
  let resolved = resolve_diag_file ~search_paths sp.d_file in
  let disp = Driver.shorten_path (Option.value resolved ~default:sp.d_file) in
  let est_gw = max 2 (String.length (string_of_int (sp.d_end.d_line + 1))) in
  Buffer.add_string buf
    (Printf.sprintf "  %s%s %s:%d:%d\n"
      (String.make (est_gw + 1) ' ') (Driver.col_cyan "┌─") disp sp.d_start.d_line sp.d_start.d_col);
  (match resolved with
  | None -> ()
  | Some path ->
    (try
      let content = In_channel.with_open_bin path In_channel.input_all in
      let all_lines = String.split_on_char '\n' content |> Array.of_list in
      let n_lines = Array.length all_lines in
      let sl = max 1 (min n_lines sp.d_start.d_line) in
      let el = max sl (min n_lines sp.d_end.d_line) in
      let ctx_lo = max 1 (sl - 1) in
      let ctx_hi = min n_lines (el + 1) in
      let gw = max 2 (String.length (string_of_int ctx_hi)) in
      let empty_gutter = String.make gw ' ' ^ " " ^ Driver.col_cyan "│" in
      Buffer.add_string buf ("  " ^ empty_gutter ^ "\n");
      let render_src_line lnum =
        let raw_line = all_lines.(lnum - 1) in
        let lnum_s = Printf.sprintf "%*d" gw lnum in
        Buffer.add_string buf (Printf.sprintf "  %s %s %s\n" (Driver.col_cyan lnum_s) (Driver.col_cyan "│") raw_line);
        if lnum = sl && sl = el then begin
          let llen = String.length raw_line in
          let sc = max 0 (min llen sp.d_start.d_col) in
          let ec = max (sc + 1) (min llen sp.d_end.d_col) in
          let span_len = max 1 (ec - sc) in
          let pad = String.make sc ' ' in
          let carets = String.make span_len (if is_err then '^' else '-') in
          let lbl = if label = "" then "" else " " ^ label in
          Buffer.add_string buf (Printf.sprintf "  %s %s%s\n" empty_gutter pad (accent (carets ^ lbl)))
        end
      in
      if el - sl <= 5 then for l = ctx_lo to ctx_hi do render_src_line l done
      else begin
        for l = ctx_lo to sl + 1 do render_src_line l done;
        Buffer.add_string buf (Printf.sprintf "  %s %s\n" (String.make gw '.' ^ " " ^ Driver.col_cyan "│") (Driver.col_dim "..."));
        for l = el - 1 to ctx_hi do render_src_line l done;
        if label <> "" then
          Buffer.add_string buf (Printf.sprintf "  %s %s\n" empty_gutter (accent ("^^^ " ^ label)))
      end;
      Buffer.add_string buf ("  " ^ empty_gutter ^ "\n")
    with _ -> ()));
  Buffer.contents buf

let render_fstar_diag ?(search_paths = []) (d : fstar_diag) =
  let is_err = (d.diag_level = "Error" || d.diag_level = "NotImplemented") in
  let lvl_str = if is_err then Driver.col_red "error" else Driver.col_yellow "warning" in
  let code_str =
    match d.diag_num with
    | Some n -> Printf.sprintf "[%s%03d]" (if is_err then "E" else "W") n
    | None -> ""
  in
  let header_prefix = Driver.col_bold (lvl_str ^ code_str) in
  let buf = Buffer.create 512 in
  let caret_label, detail_lines =
    match split_type_mismatch d.diag_msg with
    | Some (title, exp, got, expr_s, extra) ->
      Buffer.add_string buf (Printf.sprintf "%s: %s\n" header_prefix (Driver.col_bold title));
      let lbl =
        Printf.sprintf "expected %s, got %s"
          (Driver.col_green ("`" ^ exp ^ "`"))
          (Driver.col_red ("`" ^ got ^ "`"))
      in
      let notes =
        [Printf.sprintf "%s expression `%s` has type %s"
           (Driver.col_cyan "note:") expr_s (Driver.col_red ("`" ^ got ^ "`"))]
        @ (if extra <> "" then [extra] else [])
      in
      (lbl, notes)
    | None ->
      let lines = String.split_on_char '\n' d.diag_msg |> List.map String.trim |> List.filter (fun l -> l <> "") in
      let title, rest = match lines with [] -> (d.diag_level, []) | hd :: tl -> (hd, tl) in
      Buffer.add_string buf (Printf.sprintf "%s: %s\n" header_prefix (Driver.col_bold title));
      ("", rest)
  in
  (match d.diag_use with Some sp -> Buffer.add_string buf (render_span_snippet ~is_err ~label:caret_label ~search_paths sp) | None -> ());
  (match d.diag_def, d.diag_use with
  | Some def_sp, Some use_sp when def_sp.d_file <> use_sp.d_file || def_sp.d_start <> use_sp.d_start ->
    if def_sp.d_file <> "<input>" && def_sp.d_file <> "dummy" then begin
      Buffer.add_string buf (Printf.sprintf "  %s %s\n" (Driver.col_cyan "note:") (Driver.col_dim "constrained / defined here:"));
      Buffer.add_string buf (render_span_snippet ~is_err:false ~label:"" ~search_paths def_sp)
    end
  | _ -> ());
  let compact_details =
    let in_z3_note = ref false in
    let seen_unknown = ref false in
    let has_failed_prove = List.exists (String.starts_with ~prefix:"Failed to prove:") detail_lines in
    List.filter (fun l ->
      if l = "SMT solver says:" then false
      else if l = "Note:" then (in_z3_note := true; false)
      else if !in_z3_note then begin
        if String.starts_with ~prefix:"Failed to prove:" l
           || l = "In context:"
           || String.starts_with ~prefix:"VC =" l
        then (in_z3_note := false; not (String.starts_with ~prefix:"VC =" l && has_failed_prove))
        else false
      end else if String.starts_with ~prefix:"unknown because " l then begin
        if has_failed_prove || !seen_unknown then false
        else (seen_unknown := true; true)
      end else if String.starts_with ~prefix:"_anf_" l then false
      else if String.starts_with ~prefix:"VC =" l && has_failed_prove then false
      else true
    ) detail_lines
  in
  List.iter (fun l -> Buffer.add_string buf (Printf.sprintf "  %s %s\n" (Driver.col_cyan "=") l)) compact_details;
  let interesting_ctx = List.filter (fun c -> not (String.starts_with ~prefix:"@" c)) d.diag_ctx in
  let rec take n acc = function [] -> List.rev acc | _ when n <= 0 -> List.rev acc | x :: xs -> take (n - 1) (x :: acc) xs in
  (match take 3 [] interesting_ctx with
  | [] -> ()
  | frames -> Buffer.add_string buf (Printf.sprintf "  %s %s\n" (Driver.col_cyan "ctx:") (Driver.col_dim (String.concat "  ←  " frames))));
  (match d.diag_num with
  | Some 19 ->
    Buffer.add_string buf
      (Printf.sprintf "  %s %s\n" (Driver.col_cyan "tip:")
        (Driver.col_dim "run 'ravel perf --queries --brittle' or 'ravel profile <module>' if Z3 hit rlimit"))
  | _ -> ());
  Buffer.contents buf

let fstar_diag_renderer : Driver.diag_renderer = {
  diag_name = "fstar";
  is_warning = (fun line ->
    match parse_fstar_json_line line with
    | Some d -> Some (d.diag_level = "Warning")
    | None -> None);
  format_line = (fun line _is_err ->
    match parse_fstar_json_line line with
    | Some d ->
      if d.diag_level = "Error" || d.diag_level = "NotImplemented" then Some None
      else Some (Some (render_fstar_diag d))
    | None ->
      let t = String.trim line in
      if Driver.contains_sub t "error was reported" || Driver.contains_sub t "errors were reported" then Some None
      else None);
  render_failure = (fun ~prog ~args ~code ~stderr ~already_streamed:_ ->
    let raw_lines = String.split_on_char '\n' stderr in
    let smt2_paths = ref [] in
    let lines =
      List.filter (fun l ->
        if String.starts_with ~prefix:"RAVEL_SMT2:" l then begin
          smt2_paths := String.sub l 11 (String.length l - 11) :: !smt2_paths;
          false
        end else true
      ) raw_lines
    in
    let json_diags = List.filter_map parse_fstar_json_line lines in
    let diags = if json_diags <> [] then json_diags else parse_fstar_human_lines lines in
    if diags = [] && !smt2_paths = [] then false
    else begin
      prerr_endline (Printf.sprintf "%s command failed (exit %d): %s" (Driver.col_red "ravel:") code (Filename.basename prog));
      let search_paths = List.filter (fun a -> not (String.starts_with ~prefix:"-" a)) args in
      let errs = List.filter (fun d -> d.diag_level = "Error" || d.diag_level = "NotImplemented") diags in
      let to_show = if errs <> [] then errs else diags in
      List.iter (fun d -> output_string Stdlib.stderr (render_fstar_diag ~search_paths d)) to_show;
      flush Stdlib.stderr;
      List.iter (fun p ->
        let rel = Driver.shorten_path p in
        prerr_endline (Printf.sprintf "  %s %s (reproduce: %s)"
          (Driver.col_cyan "smt2:") rel (Driver.col_dim ("z3 " ^ Filename.quote rel)))
      ) (List.rev !smt2_paths);
      true
    end);
}

(* --- F* Trust Plugin --- *)
let strip_comments_preserve_lines text =
  let n = String.length text in
  let buf = Buffer.create n in
  let rec loop i depth in_line in_str =
    if i >= n then ()
    else if in_line then begin
      if text.[i] = '\n' then (Buffer.add_char buf '\n'; loop (i + 1) depth false false)
      else loop (i + 1) depth true false
    end else if in_str then begin
      if text.[i] = '\\' && i + 1 < n then loop (i + 2) depth false true
      else if text.[i] = '"' then (Buffer.add_char buf '"'; loop (i + 1) depth false false)
      else (if text.[i] = '\n' then Buffer.add_char buf '\n'; loop (i + 1) depth false true)
    end else if depth > 0 then begin
      if text.[i] = '(' && i + 1 < n && text.[i + 1] = '*' then loop (i + 2) (depth + 1) false false
      else if text.[i] = '*' && i + 1 < n && text.[i + 1] = ')' then loop (i + 2) (depth - 1) false false
      else (if text.[i] = '\n' then Buffer.add_char buf '\n'; loop (i + 1) depth false false)
    end else begin
      if text.[i] = '(' && i + 1 < n && text.[i + 1] = '*' then loop (i + 2) 1 false false
      else if text.[i] = '/' && i + 1 < n && text.[i + 1] = '/' then loop (i + 2) 0 true false
      else if text.[i] = '"' then (Buffer.add_char buf '"'; loop (i + 1) 0 false true)
      else (Buffer.add_char buf text.[i]; loop (i + 1) 0 false false)
    end
  in
  loop 0 0 false false;
  Buffer.contents buf

let is_ident_char = function 'a'..'z' | 'A'..'Z' | '0'..'9' | '_' | '\'' -> true | _ -> false

let contains_word line word =
  let n = String.length line and w = String.length word in
  let rec check i =
    if i + w > n then false
    else if String.sub line i w = word then
      let left_ok = i = 0 || not (is_ident_char line.[i - 1]) in
      let right_ok = i + w = n || not (is_ident_char line.[i + w]) in
      if left_ok && right_ok then true else check (i + 1)
    else check (i + 1)
  in
  check 0

let scan_fstar_proof_file path : Handlers.trust_finding list =
  if not (Sys.file_exists path) || Sys.is_directory path then []
  else if not (String.ends_with ~suffix:".fst" path || String.ends_with ~suffix:".fsti" path) then []
  else
    let raw = In_channel.with_open_bin path In_channel.input_all in
    let clean = strip_comments_preserve_lines raw in
    let raw_lines = String.split_on_char '\n' raw |> Array.of_list in
    let clean_lines = String.split_on_char '\n' clean in
    let findings = ref [] in
    List.iteri (fun idx cl ->
      let lnum = idx + 1 in
      let raw_line = if idx < Array.length raw_lines then String.trim raw_lines.(idx) else String.trim cl in
      let add kind = findings := { Handlers.file = path; line = lnum; kind; snippet = raw_line } :: !findings in
      if contains_word cl "admit" then add "admit"
      else if contains_word cl "magic" then add "magic"
      else if contains_word cl "assume" && (contains_word cl "val" || contains_word cl "type") then add "assume"
      else if Driver.contains_sub cl "admit_smt_queries" then add "pragma-admit"
    ) clean_lines;
    List.rev !findings

let check_fstar_exec_flags (s : Effects.exec_spec) : Handlers.trust_finding list =
  let bad = ref [] in
  let out_ctx = String.concat ", " s.outputs in
  let add kind flag =
    bad := { Handlers.file = s.prog; line = 0; kind; snippet = flag ^ " (" ^ out_ctx ^ ")" } :: !bad
  in
  let rec scan = function
    | [] -> ()
    | "--lax" :: rest -> add "lax-flag" "--lax"; scan rest
    | "--admit_smt_queries" :: "true" :: rest -> add "lax-flag" "--admit_smt_queries true"; scan rest
    | "--admit_except" :: arg :: rest -> add "lax-flag" ("--admit_except " ^ arg); scan rest
    | "--unsafe_tactic_exec" :: rest -> add "unsafe-tactic-exec" "--unsafe_tactic_exec"; scan rest
    | "--__no_positivity" :: rest -> add "no-positivity" "--__no_positivity"; scan rest
    | "--custard_sizet_width" :: "32" :: rest -> add "unsound-sizet-32" "--custard_sizet_width 32"; scan rest
    | "--expose_interfaces" :: rest -> add "expose-interfaces" "--expose_interfaces"; scan rest
    | "--proof_recovery" :: rest -> add "proof-recovery" "--proof_recovery"; scan rest
    | x :: rest ->
      if Driver.contains_sub x "admit_smt_queries=true" then add "lax-flag" x;
      scan rest
  in
  scan s.args;
  List.rev !bad

let rec rm_rf_tmp path =
  if Sys.file_exists path then begin
    let st = Unix.lstat path in
    match st.Unix.st_kind with
    | Unix.S_DIR ->
      Array.iter (fun name -> rm_rf_tmp (Filename.concat path name)) (Sys.readdir path);
      (try Unix.rmdir path with Unix.Unix_error _ -> ())
    | _ -> (try Unix.unlink path with Unix.Unix_error _ -> ())
  end

let run_proc_capture ~prog ~args ~env ?cwd () =
  let h = Proc.spawn ~prog ~args ~env ?cwd () in
  let rec wait_done () =
    match Proc.poll h with Some info -> info | None -> Unix.sleepf 0.01; wait_done ()
  in
  match wait_done () with
  | Proc.Exited { code; stdout; stderr; _ } -> (code, stdout ^ "\n" ^ stderr)
  | Proc.Signaled { signal; stderr; _ } -> (128 + signal, stderr)

let extract_json_int_field line key =
  let pat = "\"" ^ key ^ "\":" in
  let slen = String.length line and plen = String.length pat in
  let rec find i =
    if i + plen > slen then None
    else if String.sub line i plen = pat then Some (i + plen)
    else find (i + 1)
  in
  match find 0 with
  | None -> None
  | Some start ->
    let j = ref start in
    while !j < slen && (line.[!j] >= '0' && line.[!j] <= '9') do incr j done;
    if !j > start then int_of_string_opt (String.sub line start (!j - start)) else None

let parse_deep_warnings ~default_file ~kind_tag ~match_fn text : Handlers.trust_finding list =
  let out = ref [] in
  String.split_on_char '\n' text
  |> List.iter (fun line ->
    let t = String.trim line in
    if String.length t > 0 && t.[0] = '{' then begin
      match extract_json_str_field t "level" with
      | Some ("Warning" | "Error") ->
        let msg = Option.value (extract_json_str_field t "msg") ~default:t in
        let file = Option.value (extract_json_str_field t "file_name") ~default:default_file in
        let lnum = Option.value (extract_json_int_field t "line") ~default:0 in
        if match_fn (String.lowercase_ascii msg) then
          let snippet = String.split_on_char '\n' msg |> List.hd |> String.trim in
          out := { Handlers.file; line = lnum; kind = kind_tag; snippet } :: !out
      | _ -> ()
    end else if Driver.contains_sub t "* Warning " || Driver.contains_sub t "* Error " then begin
      if match_fn (String.lowercase_ascii t) then
        out := { Handlers.file = default_file; line = 0; kind = kind_tag; snippet = t } :: !out
    end);
  List.rev !out

let run_deep_fstar_assumes (specs : Effects.exec_spec list) =
  let fstar_specs = List.filter (fun (s : Effects.exec_spec) -> s.tag = "fstar") specs in
  let rec strip_args acc = function
    | [] -> List.rev acc
    | ("-c" | "--cache_checked_modules" | "--query_stats" | "-f" | "--force") :: rest -> strip_args acc rest
    | ("-o" | "--output_to" | "--message_format") :: _ :: rest -> strip_args acc rest
    | x :: rest -> strip_args (x :: acc) rest
  in
  let find_fst args = List.find_opt (fun a -> String.ends_with ~suffix:".fst" a || String.ends_with ~suffix:".fsti" a) args in
  let jobs =
    List.filter_map (fun (s : Effects.exec_spec) ->
      match find_fst s.args with
      | None -> None
      | Some src -> Some (src, s, ["-f"; "--report_assumes"; "warn"; "--message_format"; "json"] @ strip_args [] s.args)
    ) fstar_specs
  in
  let max_par = max 1 (Mem.default_config ()).max_cpus in
  let findings = ref [] in
  let rec run_batches = function
    | [] -> ()
    | rem ->
      let batch = ref [] and rest = ref [] in
      List.iteri (fun i x -> if i < max_par then batch := x :: !batch else rest := x :: !rest) rem;
      let active =
        List.map (fun (src, (s : Effects.exec_spec), args) ->
          (src, Proc.spawn ~prog:s.prog ~args ~env:s.env ?cwd:s.cwd ())
        ) (List.rev !batch)
      in
      let rec collect = function
        | [] -> ()
        | (src, h) :: tl ->
          (match Proc.poll h with
          | None -> Unix.sleepf 0.01; collect ((src, h) :: tl)
          | Some info ->
            let txt = match info with Proc.Exited { stdout; stderr; _ } -> stdout ^ "\n" ^ stderr | Proc.Signaled { stderr; _ } -> stderr in
            let is_assume_msg m =
              Driver.contains_sub m "assume" || Driver.contains_sub m "admit"
              || Driver.contains_sub m "magic" || Driver.contains_sub m "escape"
            in
            findings := !findings @ parse_deep_warnings ~default_file:src ~kind_tag:"typechecker-assume" ~match_fn:is_assume_msg txt;
            collect tl)
      in
      collect active;
      run_batches (List.rev !rest)
  in
  run_batches jobs;
  !findings

let run_deep_custard_any (specs : Effects.exec_spec list) =
  let ext_specs =
    List.filter (fun (s : Effects.exec_spec) ->
      s.tag = "fstar-ocaml" || s.tag = "fstar-krml" || String.starts_with ~prefix:"fstar-unit-" s.tag
    ) specs
  in
  let findings = ref [] in
  List.iter (fun (s : Effects.exec_spec) ->
    let tmp = Filename.temp_dir "ravel_trust_any_" "" in
    Fun.protect ~finally:(fun () -> rm_rf_tmp tmp) (fun () ->
      let rec rewrite_args acc = function
        | [] -> List.rev acc
        | "--odir" :: _ :: rest -> rewrite_args (tmp :: "--odir" :: acc) rest
        | ("-o" | "--output_to") :: out_p :: rest ->
          rewrite_args (Filename.concat tmp (Filename.basename out_p) :: "-o" :: acc) rest
        | "--message_format" :: _ :: rest -> rewrite_args acc rest
        | "--custard_warn_any" :: rest -> rewrite_args acc rest
        | x :: rest -> rewrite_args (x :: acc) rest
      in
      let args = ["--custard_warn_any"; "--message_format"; "json"] @ rewrite_args [] s.args in
      let _, txt = run_proc_capture ~prog:s.prog ~args ~env:s.env ?cwd:s.cwd () in
      let src = List.find_opt (fun a -> String.ends_with ~suffix:".fst" a) s.args |> Option.value ~default:s.prog in
      let is_any_msg m = Driver.contains_sub m "'any'" || Driver.contains_sub m "representation" || Driver.contains_sub m "coercion" in
      findings := !findings @ parse_deep_warnings ~default_file:src ~kind_tag:"custard-any" ~match_fn:is_any_msg txt)
  ) ext_specs;
  !findings

let extract_tcb_exception_reason line : string option =
  let pat = "@[tcb_exception" in
  let slen = String.length line and plen = String.length pat in
  let rec find_pat i =
    if i + plen > slen then None
    else if String.sub line i plen = pat then Some (i + plen)
    else find_pat (i + 1)
  in
  match find_pat 0 with
  | None -> None
  | Some after ->
    let rest = String.sub line after (slen - after) in
    let strip_comment_end s =
      let t = String.trim s in
      if String.ends_with ~suffix:"*)" t then
        String.trim (String.sub t 0 (String.length t - 2))
      else t
    in
    let find_quoted s =
      match String.index_opt s '"' with
      | None -> None
      | Some q1 ->
        match String.index_from_opt s (q1 + 1) '"' with
        | None -> None
        | Some q2 -> Some (String.sub s (q1 + 1) (q2 - q1 - 1))
    in
    match find_quoted rest with
    | Some q when String.trim q <> "" -> Some q
    | _ ->
      let r = strip_comment_end rest in
      if String.starts_with ~prefix:"(" r then
        let inner =
          match String.index_opt r ')' with
          | Some rp -> String.trim (String.sub r 1 (rp - 1))
          | None -> String.trim (String.sub r 1 (String.length r - 1))
        in
        Some (if inner = "" then "@[tcb_exception]" else inner)
      else if String.starts_with ~prefix:"]:" r then
        let msg = String.trim (String.sub r 2 (String.length r - 2)) in
        Some (if msg = "" then "@[tcb_exception]" else msg)
      else
        Some "@[tcb_exception]"

let check_fstar_tcb_exception_comment (f : Handlers.trust_finding) : string option =
  if f.line <= 0 then None
  else if not (String.ends_with ~suffix:".fst" f.file || String.ends_with ~suffix:".fsti" f.file) then None
  else if not (Sys.file_exists f.file) || Sys.is_directory f.file then None
  else
    let lines =
      In_channel.with_open_bin f.file In_channel.input_all
      |> String.split_on_char '\n'
      |> Array.of_list
    in
    let idx = f.line - 1 in
    if idx < 0 || idx >= Array.length lines then None
    else
      match extract_tcb_exception_reason lines.(idx) with
      | Some r -> Some r
      | None ->
        let is_comment_or_blank t =
          t = ""
          || String.starts_with ~prefix:"(*" t
          || String.starts_with ~prefix:"*" t
          || String.ends_with ~suffix:"*)" t
          || String.starts_with ~prefix:"//" t
        in
        let limit = max 0 (idx - 5) in
        let rec walk i =
          if i < limit then None
          else
            let t = String.trim lines.(i) in
            match extract_tcb_exception_reason t with
            | Some r -> Some r
            | None ->
              if is_comment_or_blank t then walk (i - 1)
              else None
        in
        walk (idx - 1)

let fstar_trust_plugin : Handlers.trust_plugin = {
  tp_name = "fstar";
  tp_is_proof_source = (fun p -> String.ends_with ~suffix:".fst" p || String.ends_with ~suffix:".fsti" p);
  tp_scan_proof_file = scan_fstar_proof_file;
  tp_check_exec_flags = check_fstar_exec_flags;
  tp_deep_check = (fun ~config specs ->
    let _ = config in
    (run_deep_fstar_assumes specs, run_deep_custard_any specs));
}

let doctor_check ~ok_tag ~warn_tag ~run_capture () =
  match run_capture "command -v fstar.exe 2>/dev/null" with
  | None -> ()
  | Some _ ->
    Printf.printf "\nF* toolchain:\n";
    (match run_capture "fstar.exe --version 2>/dev/null | head -n 1" with
    | Some v -> Printf.printf "  %s %-16s %s\n" ok_tag "version" v
    | None -> ());
    (match run_capture "fstar.exe --print_cache_version 2>/dev/null" with
    | Some cv -> Printf.printf "  %s %-16s %s\n" ok_tag "cache_version" cv
    | None -> ());
    (match run_capture "fstar.exe --locate_lib 2>/dev/null" with
    | Some lp -> Printf.printf "  %s %-16s %s\n" ok_tag "locate_lib" lp
    | None -> ());
    (match run_capture "fstar.exe --locate_z3 5.3.0 2>/dev/null" with
    | Some zp -> Printf.printf "  %s %-16s %s\n" ok_tag "locate_z3" zp
    | None -> Printf.printf "  %s %-16s default/not located\n" warn_tag "locate_z3")


let () =
  List.iter Sched.register_compiler_tool ["fstar.exe"; "fstar"; "z3"; "krml"];
  Driver.register_diag_renderer fstar_diag_renderer;
  Handlers.register_trust_plugin fstar_trust_plugin;
  Handlers.register_trust_allow_fn check_fstar_tcb_exception_comment;
  Sched.register_exec_hook {
    match_tag = (fun tag -> String.starts_with ~prefix:"fstar" tag);
    on_success = (fun ~state_dir:_ ~shared_dir ~trace ~exec_key ~stdout ~stderr ->
      let qs = parse_query_stats (stdout ^ "\n" ^ stderr) in
      Trace.record_queries trace exec_key qs;
      match shared_dir with
      | Some sdir -> Trace.shared_store_queries sdir exec_key qs
      | None -> ());
    on_failure = (fun ~state_dir ~cwd ~since_time ~stdout:_ ~stderr:_ ->
      collect_failing_smt2 ~state_dir ~cwd_opt:cwd ~since_time
      |> List.map (fun p -> "RAVEL_SMT2:" ^ p));
  };
  Driver.register_command {
    cmd_names = ["quake"];
    cmd_usage = "quake <module>     Run parallel Z3 random-seed sweeps to detect flaky proofs";
    cmd_run = run_quake_cmd;
  };
  Driver.register_command {
    cmd_names = ["profile"];
    cmd_usage = "profile <module>   Profile F* per-declaration timing & compiler phases";
    cmd_run = run_profile_cmd;
  };
  Driver.register_perf_hook {
    on_perf_queries = run_perf_queries_cmd;
    on_perf_summary = (fun ~state_dir ~target ->
      let qrep = perf_queries ~state_dir target in
      if qrep.total_queries > 0 then
        Printf.printf "\n%s\n"
          (Driver.col_dim (Printf.sprintf "F* SMT stats: %d queries (%.2fs Z3). Run 'ravel perf --queries' to inspect slow VCs."
            qrep.total_queries (float_of_int qrep.total_z3_ms /. 1000.0))));
  }

let env ?(id = "fstar.ocamlenv") ?(fstar = "fstar.exe") ?base () =
  let base_env =
    match base with
    | Some e -> e
    | None -> Env.sanitized () |> Env.with_android_libm
  in
  Env.capture_shell ~id base_env
    (Printf.sprintf "eval \"$(opam env 2>/dev/null || true)\" && eval \"$(%s --ocamlenv)\""
      (Filename.quote fstar))

let build_ocaml_exe
    ?(env = Env.current ())
    ?(fstar = "fstar.exe")
    ?(includes = [])
    ?(cache_dir = ".cache")
    ?warn_error
    ?(flags = [])
    ?(ocaml_flags = ["-w"; "-6"])
    ?(packages = ["batteries"; "zarith"; "ppx_deriving.show"; "ppx_deriving_yojson"; "stdint"; "yojson"])
    ?entries
    ?(build_dir = "dist/fstar-build")
    ?(runtime_dir = "dist/fstar-runtime")
    ?(out_file = "Custard.ml")
    ?(strip = true)
    ~roots
    ~out
    entry
  =
  let all_checked = Effects.par_map (fun f -> Effects.need ("fstar:" ^ f)) roots in
  let entries_list = Option.value entries ~default:roots in
  let extracted_ml =
    extract_ocaml
      ~env ~fstar ~includes ~cache_dir ?warn_error ~flags
      ~inputs:all_checked
      ~entries:entries_list
      ~out_dir:build_dir
      ~out_file
      entry
  in
  let runtime_cmxs = build_app_runtime ~env ~fstar ~packages ~out_dir:runtime_dir () in
  let app_root = runtime_app_dir ~env ~fstar () in
  let rt_includes =
    [
      runtime_dir;
      app_root;
      Filename.concat app_root "ints";
      Filename.concat app_root "floats";
      Filename.dirname app_root;
    ]
    |> List.filter (fun d -> d = runtime_dir || Sys.file_exists d)
  in
  let cmx_out = Filename.concat build_dir (Filename.chop_extension out_file ^ ".cmx") in
  let main_cmx =
    Ocaml.compile_opt
      ~env ~flags:ocaml_flags ~packages ~includes:rt_includes
      ~inputs:(extracted_ml :: runtime_cmxs) ~out:cmx_out extracted_ml.path
  in
  Ocaml.link_opt ~env ~packages ~includes:rt_includes ~strip ~out (runtime_cmxs @ [main_cmx])

let init () = ()
