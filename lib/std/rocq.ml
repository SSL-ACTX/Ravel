open Ravel_kernel

let parse_coqdep = Cc.parse_makefile_deps

let coqdep ?(env = Env.current ()) ?(coqdep_bin = "coqdep") ?(flags = []) files =
  let contents = List.map Effects.read_file files in
  let input = String.concat "\000" ([coqdep_bin] @ flags @ files @ contents) in
  let raw =
    Effects.oracle ~persist:true ~id:"rocq.coqdep" ~input (fun () ->
      Env.run_capture ~env coqdep_bin (flags @ files))
  in
  parse_coqdep raw

let compile
    ?(env = Env.current ())
    ?(rocq = "rocqc")
    ?(flags = [])
    ?(inputs = [])
    ?(mem_hint_kb = 160_000)
    ~out
    v_file
  =
  ignore (Effects.read_file v_file);
  let args = flags @ ["-o"; out; v_file] in
  List.hd (Effects.exec ~tag:"rocq" ~env ~inputs:(Artifact.of_file v_file :: inputs) ~mem_hint_kb ~outputs:[out] rocq args)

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

let scan_rocq_proof_file path : Handlers.trust_finding list =
  if not (Sys.file_exists path) || Sys.is_directory path || not (String.ends_with ~suffix:".v" path) then []
  else
    let raw = In_channel.with_open_bin path In_channel.input_all in
    let lines = String.split_on_char '\n' raw in
    let findings = ref [] in
    List.iteri (fun idx l ->
      let t = String.trim l in
      let add kind = findings := { Handlers.file = path; line = idx + 1; kind; snippet = t } :: !findings in
      if contains_word t "Admitted" then add "Admitted"
      else if contains_word t "admit" then add "admit"
      else if contains_word t "Axiom" || contains_word t "Conjecture" then add "axiom"
    ) lines;
    List.rev !findings

let () =
  List.iter Sched.register_compiler_tool ["rocqc"; "coqc"; "coqdep"];
  Handlers.register_trust_plugin {
    tp_name = "rocq";
    tp_is_proof_source = (fun p -> String.ends_with ~suffix:".v" p);
    tp_scan_proof_file = scan_rocq_proof_file;
    tp_check_exec_flags = (fun _ -> []);
    tp_deep_check = (fun ~config:_ _ -> ([], []));
  }
