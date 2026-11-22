open Ravel_kernel

type status = Sat | Unsat | Unknown of int

let dimacs ~num_vars clauses =
  let buf = Buffer.create 256 in
  Buffer.add_string buf (Printf.sprintf "p cnf %d %d\n" num_vars (List.length clauses));
  List.iter (fun clause ->
    List.iter (fun lit ->
      Buffer.add_string buf (string_of_int lit ^ " ")
    ) clause;
    Buffer.add_string buf "0\n"
  ) clauses;
  Buffer.contents buf

let write_dimacs ~path ~num_vars clauses =
  Fs.write_file path (dimacs ~num_vars clauses)

let extract_model text =
  let acc = ref [] in
  String.split_on_char '\n' text
  |> List.iter (fun line ->
    let t = String.trim line in
    if String.starts_with ~prefix:"v " t || t = "v" then begin
      let rest = if String.length t > 1 then String.sub t 1 (String.length t - 1) else "" in
      String.split_on_char ' ' rest
      |> List.iter (fun tok ->
        let w = String.trim tok in
        if w <> "" then
          match int_of_string_opt w with
          | Some 0 -> ()
          | Some lit -> acc := lit :: !acc
          | None -> ())
    end);
  List.rev !acc

let known_cadical_candidates = [
  "/data/data/com.termux/files/home/bin/cadical";
  "/data/data/com.termux/files/usr/bin/cadical";
  "/data/data/com.termux/files/usr/local/bin/cadical";
  "/usr/local/bin/cadical";
  "/usr/bin/cadical";
]

let is_executable_file path =
  try
    let st = Unix.stat path in
    st.Unix.st_kind = Unix.S_REG && (st.Unix.st_perm land 0o111) <> 0
  with Unix.Unix_error _ -> false

let resolve_cadical env cadical =
  if cadical <> "cadical" then Proc.resolve_prog_in_env env cadical
  else
    let from_env =
      match Env.get "PATH" env with
      | None -> None
      | Some p ->
        String.split_on_char ':' p
        |> List.find_map (fun dir ->
          let full = Filename.concat dir "cadical" in
          if is_executable_file full then Some full else None)
    in
    match from_env with
    | Some p -> p
    | None ->
      (match List.find_opt is_executable_file known_cadical_candidates with
      | Some p -> p
      | None -> Proc.resolve_prog_in_env env "cadical")

let solve ?(env = Env.current ()) ?(cadical = "cadical") ?(flags = []) cnf_path =
  let resolved = resolve_cadical env cadical in
  let args = flags @ [cnf_path] in
  let h = Proc.spawn ~prog:resolved ~args ~env () in
  let rec wait_loop () =
    match Proc.poll h with
    | None -> Unix.sleepf 0.002; wait_loop ()
    | Some (Proc.Exited { code; stdout; stderr; _ }) ->
      let st =
        match code with
        | 10 -> Sat
        | 20 -> Unsat
        | c -> Unknown c
      in
      (st, stdout, stderr)
    | Some (Proc.Signaled { signal; stderr; _ }) ->
      (Unknown (128 + signal), "", stderr)
  in
  wait_loop ()

let prove_unsat
    ?(env = Env.current ())
    ?(cadical = "cadical")
    ?(binary = false)
    ?(flags = [])
    ?(mem_hint_kb = 128_000)
    ?(deps = [])
    ~out_lrat
    cnf_path
  =
  let resolved_cadical = resolve_cadical env cadical in
  let lrat_flag =
    if binary then ["--lrat"; "--no-factor"]
    else ["--lrat"; "--no-binary"; "--no-factor"]
  in
  let args = lrat_flag @ flags @ [cnf_path; out_lrat] in
  let inputs = Effects.input_file cnf_path :: deps in
  Effects.exec1
    ~tag:"cadical"
    ~env
    ~ok_codes:[20]
    ~inputs
    ~mem_hint_kb
    ~out:out_lrat
    resolved_cadical
    args

let prove_unsat_cnf
    ?env
    ?cadical
    ?binary
    ?flags
    ?mem_hint_kb
    ?deps
    ~out_cnf
    ~out_lrat
    cnf_text
  =
  let unchanged =
    Sys.file_exists out_cnf
    && not (Sys.is_directory out_cnf)
    && Digest.equal (Digest.file out_cnf) (Digest.string cnf_text)
  in
  if not unchanged then Fs.write_file out_cnf cnf_text;
  prove_unsat ?env ?cadical ?binary ?flags ?mem_hint_kb ?deps ~out_lrat out_cnf

let infer_num_vars clauses =
  List.fold_left (fun mv cls ->
    List.fold_left (fun m lit -> max m (abs lit)) mv cls
  ) 1 clauses

let prove_clauses
    ?env
    ?cadical
    ?binary
    ?flags
    ?mem_hint_kb
    ?deps
    ?num_vars
    ~out_cnf
    ~out_lrat
    clauses
  =
  let nv = match num_vars with Some n -> n | None -> infer_num_vars clauses in
  let cnf_text = dimacs ~num_vars:nv clauses in
  prove_unsat_cnf ?env ?cadical ?binary ?flags ?mem_hint_kb ?deps ~out_cnf ~out_lrat cnf_text

let is_cadical_prog prog =
  let b = Filename.basename prog in
  b = "cadical" || String.starts_with ~prefix:"cadical" b

let cadical_diag_renderer : Driver.diag_renderer = {
  diag_name = "cadical";
  is_warning = (fun line ->
    let t = String.trim line in
    if String.starts_with ~prefix:"c " t || t = "c" then Some false
    else None);
  format_line = (fun line _is_err ->
    let t = String.trim line in
    if t = "s UNSATISFIABLE" then Some (Some (Driver.col_green ("  │ " ^ line)))
    else if t = "s SATISFIABLE" then Some (Some (Driver.col_red ("  │ " ^ line)))
    else if String.starts_with ~prefix:"s " t then Some (Some (Driver.col_yellow ("  │ " ^ line)))
    else if String.starts_with ~prefix:"c " t || t = "c" then Some (Some (Driver.col_dim ("  │ " ^ line)))
    else if Driver.contains_sub t "error:" || Driver.contains_sub t "Error:" then
      Some (Some (Driver.col_red ("  │ " ^ line)))
    else None);
  render_failure = (fun ~prog ~args:_ ~code ~stderr ~already_streamed ->
    if not (is_cadical_prog prog) then false
    else begin
      prerr_endline (Printf.sprintf "%s command failed (exit %d): %s"
        (Driver.col_red "ravel:") code (Filename.basename prog));
      if code = 10 then begin
        prerr_endline (Printf.sprintf "%s: %s"
          (Driver.col_bold (Driver.col_red "error[SAT]"))
          (Driver.col_bold "formula is satisfiable (cannot generate UNSAT refutation proof)"));
        let model = extract_model stderr in
        if model <> [] then begin
          let shown =
            let rec take n acc = function
              | [] -> List.rev acc
              | _ when n <= 0 -> List.rev acc
              | x :: xs -> take (n - 1) (x :: acc) xs
            in
            let m = take 16 [] model in
            String.concat " " (List.map string_of_int m)
            ^ (if List.length model > 16 then " ..." else "")
          in
          prerr_endline (Printf.sprintf "  %s witness model: [%s]" (Driver.col_cyan "note:") shown)
        end
      end else if not already_streamed && stderr <> "" then begin
        String.split_on_char '\n' stderr
        |> List.iter (fun l ->
          let t = String.trim l in
          if t <> "" && not (String.starts_with ~prefix:"c " t || t = "c") then
            prerr_endline ("  │ " ^ l))
      end;
      true
    end);
}

let doctor_check ~ok_tag ~warn_tag ~run_capture () =
  let resolved = resolve_cadical (Env.current ()) "cadical" in
  if not (is_executable_file resolved) then ()
  else begin
    Printf.printf "\nCaDiCaL SAT solver:\n";
    Printf.printf "  %s %-16s %s\n" ok_tag "cadical" resolved;
    let q = Filename.quote resolved in
    (match run_capture (q ^ " --version 2>/dev/null | head -n 1") with
    | Some v when v <> "" -> Printf.printf "  %s %-16s %s\n" ok_tag "version" v
    | _ -> Printf.printf "  %s %-16s not reported\n" warn_tag "version");
    (match run_capture (q ^ " --help 2>/dev/null | grep -q -- --lrat && echo ok") with
    | Some "ok" -> Printf.printf "  %s %-16s --lrat supported\n" ok_tag "lrat"
    | _ -> Printf.printf "  %s %-16s --lrat flag not advertised\n" warn_tag "lrat")
  end

let init () = ()

let () =
  Sched.register_compiler_tool "cadical";
  Driver.register_diag_renderer cadical_diag_renderer
