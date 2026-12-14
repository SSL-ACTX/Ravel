open Ravel_kernel

type t = (string * string) list
type os = [ `Linux | `Android | `Macos ]

let parse_kv s =
  match String.index_opt s '=' with
  | None -> None
  | Some i -> Some (String.sub s 0 i, String.sub s (i + 1) (String.length s - i - 1))

let current () =
  Unix.environment () |> Array.to_list |> List.filter_map parse_kv

let sanitized ?(extra_volatile = []) () =
  let is_volatile k =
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
    || String.starts_with ~prefix:"SHELL_CMD" k
    || String.starts_with ~prefix:"TERMUX_APP" k
    || String.starts_with ~prefix:"TERM_" k
    || String.starts_with ~prefix:"ITERM_" k
    || String.starts_with ~prefix:"STARSHIP_" k
    || String.starts_with ~prefix:"CAUSM_" k
    || String.starts_with ~prefix:"SHELL" k
    || String.starts_with ~prefix:"ANTIGRAVITY_" k
    || String.starts_with ~prefix:"GEMINI_" k
    || String.starts_with ~prefix:"SSH_" k
    || String.starts_with ~prefix:"TMUX" k
    || String.starts_with ~prefix:"XDG_SESSION_" k
    || k = "RAVEL_DRIVER_EPOCH" || k = "RAVEL_SHARED_CAS"
    || k = "RAVEL_PERMA" || k = "RAVEL_PERMA_DIR" || k = "RAVEL_REFRESH_PERMA"
    || String.starts_with ~prefix:"ANDROID_SOCKET_" k
    || String.ends_with ~suffix:"_PID" k
    || List.mem k extra_volatile
  in
  current () |> List.filter (fun (k, _) -> not (is_volatile k))

let inherit_vars keys =
  List.filter_map (fun k -> Option.map (fun v -> (k, v)) (Sys.getenv_opt k)) keys

let get k env = List.assoc_opt k env

let set k v env =
  (k, v) :: List.remove_assoc k env

let prepend_path var entry env =
  match get var env with
  | None | Some "" -> set var entry env
  | Some old -> set var (entry ^ ":" ^ old) env

let detect_os () =
  if Option.is_some (Sys.getenv_opt "TERMUX_VERSION")
     || Sys.file_exists "/system/build.prop"
  then `Android
  else
    let ic = Unix.open_process_in "uname -s 2>/dev/null" in
    let u = try String.trim (input_line ic) with _ -> "" in
    ignore (Unix.close_process_in ic);
    if u = "Darwin" then `Macos else `Linux

let when_os target f env =
  if detect_os () = target then f env else env

let with_android_libm env =
  when_os `Android (fun e ->
    if Sys.file_exists "/system/lib64/libm.so" then set "LD_PRELOAD" "/system/lib64/libm.so" e
    else if Sys.file_exists "/system/lib/libm.so" then set "LD_PRELOAD" "/system/lib/libm.so" e
    else e) env

let run_capture ~env ?cwd ?stdin prog args =
  let h = Proc.spawn ~prog ~args ~env ?cwd ?stdin () in
  let rec wait_loop () =
    match Proc.poll h with
    | None -> Unix.sleepf 0.002; wait_loop ()
    | Some (Proc.Exited { code = 0; stdout; _ }) -> stdout
    | Some (Proc.Exited { code; stderr; _ }) ->
      failwith (Printf.sprintf "Env.run_capture(%s): exit %d: %s" prog code stderr)
    | Some (Proc.Signaled { signal; stderr; _ }) ->
      failwith (Printf.sprintf "Env.run_capture(%s): signal %d: %s" prog signal stderr)
  in
  wait_loop ()

let which_in_env env prog =
  if String.contains prog '/' then
    if Sys.file_exists prog && not (Sys.is_directory prog) then Some prog else None
  else
    match get "PATH" env with
    | None -> None
    | Some p ->
      String.split_on_char ':' p
      |> List.find_map (fun dir ->
        let full = Filename.concat dir prog in
        if Sys.file_exists full && not (Sys.is_directory full) then Some full else None)

let require_tools env tools =
  let path_val = Option.value (get "PATH" env) ~default:"" in
  let input = String.concat "\000" (path_val :: tools) in
  let raw =
    Effects.oracle ~persist:true ~id:"env.require_tools" ~input (fun () ->
      let pairs =
        List.map (fun tool ->
          match which_in_env env tool with
          | Some p -> tool ^ "=" ^ p
          | None -> failwith ("Missing required tool on PATH: " ^ tool)
        ) tools
      in
      String.concat "\n" pairs)
  in
  String.split_on_char '\n' raw |> List.filter_map parse_kv

let capture_shell ?(id = "env.capture_shell") env cmd =
  let env_sig =
    List.sort (fun (a, _) (b, _) -> String.compare a b) env
    |> List.map (fun (k, v) -> k ^ "=" ^ v)
    |> String.concat "\000"
  in
  let raw =
    Effects.oracle ~persist:true ~id ~input:(cmd ^ "\000" ^ env_sig) (fun () ->
      run_capture ~env "sh" ["-c"; cmd ^ " && env"])
  in
  let merged = ref env in
  let is_shell_noise = function
    | "PWD" | "OLDPWD" | "SHLVL" | "_" -> true
    | _ -> false
  in
  String.split_on_char '\n' raw
  |> List.iter (fun line ->
    match parse_kv line with
    | Some (k, v) when not (is_shell_noise k) -> merged := set k v !merged
    | _ -> ());
  !merged
