(* effects.ml *)
type exec_spec = {
  tag : string;
  prog : string;
  args : string list;
  env : (string * string) list;
  cwd : string option;
  stdin : string option;
  stdout_to : string option;
  inputs : Artifact.t list;
  outputs : string list;
  cutoff_fn : (Artifact.t list -> Digest.t option) option;
  mem_hint_kb : int option;
  filter_out : (string -> string option) option;
  ok_codes : int list;
  check : (code:int -> stdout:string -> stderr:string -> (unit, string) result) option;
}

type _ Effect.t +=
  | Need : string -> Artifact.t Effect.t
  | Need_cutoff : string -> Artifact.t Effect.t
  | Read_file : string -> string Effect.t
  | Exec : exec_spec -> Artifact.t list Effect.t
  | Oracle : { id : string; input : string; persist : bool; fn : unit -> string } -> string Effect.t
  | Par : (unit -> 'a) list -> 'a list Effect.t

let need key = Effect.perform (Need key)
let need_cutoff key = Effect.perform (Need_cutoff key)
let read_file path = Effect.perform (Read_file path)

let input_file ?cutoff path =
  ignore (read_file path);
  Artifact.of_file ?cutoff path

let input_files paths =
  List.map (fun p -> input_file p) paths

let is_volatile_env_var k =
  k = "_" || k = "OLDPWD" || k = "PWD" || k = "SHLVL"
  || k = "TERM" || k = "COLORTERM" || k = "TTY" || k = "WINDOWID"
  || k = "PAGER" || k = "EDITOR" || k = "VISUAL"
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
  || String.starts_with ~prefix:"SSH_" k
  || String.starts_with ~prefix:"TMUX" k
  || String.starts_with ~prefix:"XDG_SESSION_" k
  || String.starts_with ~prefix:"RAVEL_" k
  || String.starts_with ~prefix:"CAUSM_" k
  || String.starts_with ~prefix:"ANDROID_SOCKET_" k
  || String.ends_with ~suffix:"_PID" k

let default_env () =
  Unix.environment ()
  |> Array.to_list
  |> List.filter_map (fun s ->
    match String.index_opt s '=' with
    | None -> None
    | Some i ->
      let k = String.sub s 0 i in
      if is_volatile_env_var k then None
      else Some (k, String.sub s (i + 1) (String.length s - i - 1)))

let exec
    ?(tag = "exec")
    ?(env = default_env ())
    ?cwd
    ?stdin
    ?stdout_to
    ?(inputs = [])
    ?cutoff_fn
    ?mem_hint_kb
    ?filter_out
    ?(ok_codes = [0])
    ?check
    ~outputs
    prog
    args
  =
  Effect.perform
    (Exec { tag; prog; args; env; cwd; stdin; stdout_to; inputs; outputs; cutoff_fn; mem_hint_kb; filter_out; ok_codes; check })

let exec1
    ?(tag = "exec")
    ?env
    ?cwd
    ?stdin
    ?stdout_to
    ?inputs
    ?cutoff_fn
    ?mem_hint_kb
    ?filter_out
    ?ok_codes
    ?check
    ~out
    prog
    args
  =
  match
    exec ~tag ?env ?cwd ?stdin ?stdout_to ?inputs ?cutoff_fn ?mem_hint_kb ?filter_out ?ok_codes ?check
      ~outputs:[out] prog args
  with
  | [a] -> a
  | _ -> failwith ("Effects.exec1: expected single output for " ^ out)

let exec_unit
    ?(tag = "exec")
    ?env
    ?cwd
    ?stdin
    ?inputs
    ?mem_hint_kb
    ?filter_out
    ?ok_codes
    ?check
    ?(name = tag)
    prog
    args
  =
  let _ =
    exec ~tag ?env ?cwd ?stdin ?inputs ?mem_hint_kb ?filter_out ?ok_codes ?check
      ~outputs:[] prog args
  in
  Artifact.virtual_ name (Option.value inputs ~default:[])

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

let expect_fail
    ?(tag = "expect-fail")
    ?env
    ?cwd
    ?stdin
    ?inputs
    ?mem_hint_kb
    ?filter_out
    ?(codes = [])
    ?(expect_any = [])
    ?name
    prog
    args
  =
  let check ~code ~stdout ~stderr =
    let code_ok =
      if codes = [] then code <> 0 else List.mem code codes
    in
    if not code_ok then
      Error (Printf.sprintf "expected failure exit code, got %d" code)
    else if expect_any = [] then Ok ()
    else
      let combined =
        match stdout, stderr with
        | "", s | s, "" -> s
        | o, e -> o ^ "\n" ^ e
      in
      if List.exists (fun sub -> contains_sub combined sub) expect_any then Ok ()
      else
        Error
          (Printf.sprintf "failure output did not contain any of [%s]"
            (String.concat "; " (List.map (Printf.sprintf "%S") expect_any)))
  in
  exec_unit ~tag ?env ?cwd ?stdin ?inputs ?mem_hint_kb ?filter_out ~ok_codes:[] ~check ?name prog args

let oracle ?(persist = false) ~id ~input fn = Effect.perform (Oracle { id; input; persist; fn })
let par thunks = Effect.perform (Par thunks)
let par_map f xs = par (List.map (fun x () -> f x) xs)
