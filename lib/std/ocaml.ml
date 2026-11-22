open Ravel_kernel

let ocamlfind_query ?(env = Env.current ()) pkg =
  let opam_prefix = Option.value (Env.get "OPAM_SWITCH_PREFIX" env) ~default:"" in
  Effects.oracle ~persist:true ~id:"ocamlfind.query" ~input:(pkg ^ "\000" ^ opam_prefix) (fun () ->
    String.trim (Env.run_capture ~env "ocamlfind" ["query"; pkg]))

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

let parse_ocamldep raw =
  String.split_on_char '\n' raw
  |> List.filter_map (fun line ->
    let t = String.trim line in
    if t = "" then None
    else
      match String.rindex_opt t ':' with
      | None -> None
      | Some idx ->
        let file = String.trim (String.sub t 0 idx) in
        let mods = String.sub t (idx + 1) (String.length t - idx - 1) |> split_ws in
        Some (file, mods))

let tool_fingerprint env prog =
  let resolved = Proc.resolve_prog_in_env env prog in
  if Sys.file_exists resolved && not (Sys.is_directory resolved) then
    Digest.to_raw_bytes (Digest.file resolved)
  else prog

let dep_scan ?(env = Env.current ()) ?(ocamldep = "ocamldep") ?(flags = []) files =
  if files = [] then []
  else begin
    let b = Digest.Builder.create "OCAMLDEP_V1" in
    Digest.Builder.add_str b (tool_fingerprint env ocamldep);
    Digest.Builder.add_str_list b flags;
    let sorted = List.sort String.compare files in
    Digest.Builder.add_int b (List.length sorted);
    List.iter (fun f ->
      Digest.Builder.add_str b f;
      if Sys.file_exists f && not (Sys.is_directory f) then
        Digest.Builder.add_digest b (Digest.file f)
    ) sorted;
    let raw =
      Effects.oracle ~persist:true ~id:"ocaml.dep_scan"
        ~input:(Digest.to_raw_bytes (Digest.Builder.finish b))
        (fun () -> Env.run_capture ~env ocamldep ("-modules" :: flags @ files))
    in
    parse_ocamldep raw
  end

let menhir ?(env = Env.current ()) ?(flags = []) ~out_dir mly =
  ignore (Effects.read_file mly);
  let stem = Filename.chop_extension (Filename.basename mly) in
  let base = Filename.concat out_dir stem in
  let ml = base ^ ".ml" in
  let mli = base ^ ".mli" in
  let args = flags @ ["--base"; base; mly] in
  Effects.exec ~tag:"menhir" ~env ~inputs:[Artifact.of_file mly] ~outputs:[ml; mli] "menhir" args

let ocamllex ?(env = Env.current ()) ~out mll =
  ignore (Effects.read_file mll);
  List.hd (Effects.exec ~tag:"ocamllex" ~env ~inputs:[Artifact.of_file mll] ~outputs:[out] "ocamllex" ["-o"; out; mll])

let pkg_flags packages =
  if packages = [] then [] else ["-package"; String.concat "," packages]

let inc_flags includes =
  List.concat_map (fun d -> ["-I"; d]) includes

let compile_cmi
    ?(env = Env.current ())
    ?(packages = [])
    ?(includes = [])
    ?(flags = [])
    ?(inputs = [])
    ~out
    mli
  =
  ignore (Effects.read_file mli);
  let prog, base_args =
    if packages = [] then "ocamlopt", []
    else "ocamlfind", ["ocamlopt"] @ pkg_flags packages
  in
  let args = base_args @ inc_flags includes @ flags @ ["-c"; mli; "-o"; out] in
  let src_art =
    match List.find_opt (fun (a : Artifact.t) -> a.path = mli) inputs with
    | Some a -> a
    | None -> Artifact.of_file mli
  in
  let all_inputs = src_art :: List.filter (fun (a : Artifact.t) -> a.path <> mli) inputs in
  List.hd (Effects.exec ~tag:"ocamlopt-cmi" ~env ~inputs:all_inputs ~outputs:[out] prog args)

let compile_opt
    ?(env = Env.current ())
    ?(packages = [])
    ?(includes = [])
    ?(flags = [])
    ?(inputs = [])
    ~out
    src
  =
  ignore (Effects.read_file src);
  let prog, base_args =
    if packages = [] then "ocamlopt", []
    else "ocamlfind", ["ocamlopt"] @ pkg_flags packages
  in
  let args = base_args @ inc_flags includes @ flags @ ["-c"; src; "-o"; out] in
  let cmi_path = Filename.chop_extension out ^ ".cmi" in
  let cutoff_fn _ =
    if Sys.file_exists cmi_path then Some (Digest.file cmi_path) else None
  in
  let has_mli =
    String.ends_with ~suffix:".ml" src
    && Sys.file_exists (Filename.chop_extension src ^ ".mli")
  in
  let outputs =
    if Filename.check_suffix out ".cmx" then
      let o_path = Filename.chop_extension out ^ ".o" in
      if has_mli then [out; o_path] else [out; o_path; cmi_path]
    else [out]
  in
  let src_art =
    match List.find_opt (fun (a : Artifact.t) -> a.path = src) inputs with
    | Some a -> a
    | None -> Artifact.of_file src
  in
  let all_inputs = src_art :: List.filter (fun (a : Artifact.t) -> a.path <> src) inputs in
  List.hd (Effects.exec ~tag:"ocamlopt" ~env ~inputs:all_inputs ~cutoff_fn ~outputs prog args)

let register_tree
    ?(rule_prefix = "ocaml:")
    ?(env = Env.current ())
    ?(packages = [])
    ?(includes = [])
    ?(flags = [])
    ?(out_dir = "dist/ocaml-obj")
    reg
    srcs
  =
  let mod_of_path p = String.capitalize_ascii (Filename.chop_extension (Filename.basename p)) in
  let ml_tbl = Hashtbl.create 32 in
  let mli_tbl = Hashtbl.create 32 in
  List.iter (fun p ->
    let m = mod_of_path p in
    if String.ends_with ~suffix:".mli" p then Hashtbl.replace mli_tbl m p
    else if String.ends_with ~suffix:".ml" p then Hashtbl.replace ml_tbl m p
  ) srcs;
  let all_includes =
    (out_dir :: includes @ List.map Filename.dirname srcs)
    |> List.sort_uniq String.compare
  in
  let dep_map = lazy (
    let pairs = dep_scan ~env srcs in
    let tbl = Hashtbl.create 32 in
    List.iter (fun (f, mods) -> Hashtbl.replace tbl f mods) pairs;
    tbl
  ) in
  let cmx_prefix = rule_prefix ^ "cmx:" in
  let cmi_prefix = rule_prefix ^ "cmi:" in
  Sched.add_matcher reg (fun key ->
    if String.starts_with ~prefix:cmi_prefix key then
      let m = String.sub key (String.length cmi_prefix) (String.length key - String.length cmi_prefix) in
      Option.map (fun mli -> fun () ->
        let tbl = Lazy.force dep_map in
        let deps =
          Option.value (Hashtbl.find_opt tbl mli) ~default:[]
          |> List.filter (fun dm -> dm <> m && (Hashtbl.mem ml_tbl dm || Hashtbl.mem mli_tbl dm))
        in
        let dep_arts =
          Effects.par_map (fun dm ->
            if Hashtbl.mem mli_tbl dm then Effects.need (cmi_prefix ^ dm)
            else Effects.need_cutoff (cmx_prefix ^ dm)
          ) deps
        in
        let out = Filename.concat out_dir (Filename.chop_extension (Filename.basename mli) ^ ".cmi") in
        compile_cmi ~env ~packages ~includes:all_includes ~flags ~inputs:dep_arts ~out mli
      ) (Hashtbl.find_opt mli_tbl m)
    else if String.starts_with ~prefix:cmx_prefix key then
      let m = String.sub key (String.length cmx_prefix) (String.length key - String.length cmx_prefix) in
      Option.map (fun ml -> fun () ->
        let tbl = Lazy.force dep_map in
        let own_cmi =
          match Hashtbl.find_opt mli_tbl m with
          | Some _ -> [Effects.need (cmi_prefix ^ m)]
          | None -> []
        in
        let deps =
          Option.value (Hashtbl.find_opt tbl ml) ~default:[]
          |> List.filter (fun dm -> dm <> m && (Hashtbl.mem ml_tbl dm || Hashtbl.mem mli_tbl dm))
        in
        let dep_arts =
          Effects.par_map (fun dm ->
            if Hashtbl.mem mli_tbl dm then Effects.need (cmi_prefix ^ dm)
            else Effects.need_cutoff (cmx_prefix ^ dm)
          ) deps
        in
        let out = Filename.concat out_dir (Filename.chop_extension (Filename.basename ml) ^ ".cmx") in
        compile_opt ~env ~packages ~includes:all_includes ~flags ~inputs:(own_cmi @ dep_arts) ~out ml
      ) (Hashtbl.find_opt ml_tbl m)
    else None)

let link_opt
    ?(env = Env.current ())
    ?(packages = [])
    ?(includes = [])
    ?(flags = [])
    ?(inputs = [])
    ?(strip = true)
    ~out
    mods
  =
  let prog, base_args =
    if packages = [] then "ocamlopt", []
    else "ocamlfind", ["ocamlopt"; "-linkpkg"] @ pkg_flags packages
  in
  let strip_flags =
    if strip && not (List.mem "-g" flags) then ["-ccopt"; "-s"] else []
  in
  let mod_paths = List.map (fun (a : Artifact.t) -> a.path) mods in
  let args = base_args @ inc_flags includes @ strip_flags @ flags @ mod_paths @ ["-o"; out] in
  List.hd (Effects.exec ~tag:"ocamlopt-link" ~env ~inputs:(mods @ inputs) ~outputs:[out] prog args)

let archive_cmxa ?(env = Env.current ()) ?(flags = []) ~out mods =
  let mod_paths = List.map (fun (a : Artifact.t) -> a.path) mods in
  let args = ["-a"] @ flags @ mod_paths @ ["-o"; out] in
  List.hd (Effects.exec ~tag:"ocamlopt-a" ~env ~inputs:mods ~outputs:[out] "ocamlopt" args)
