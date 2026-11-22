external c_spawn :
  string -> string array -> string array -> string option ->
  Unix.file_descr * Unix.file_descr * Unix.file_descr -> int
  = "ravel_spawn"

type wait_raw =
  | Still_running
  | Raw_exited of int * int * int * int
  | Raw_signaled of int * int
[@@warning "-37"]

external c_wait4_nonblock : int -> wait_raw = "ravel_wait4_nonblock"
external pid_alive : int -> bool = "ravel_pid_alive"
external ficlone : Unix.file_descr -> Unix.file_descr -> bool = "ravel_ficlone"
external term_width : unit -> int = "ravel_term_width"

type exit_info =
  | Exited of { code : int; peak_rss_kb : int; user_ms : int; sys_ms : int; stdout : string; stderr : string }
  | Signaled of { signal : int; peak_rss_kb : int; stdout : string; stderr : string }

type handle = {
  pid : int;
  stdout_fd : Unix.file_descr;
  stderr_fd : Unix.file_descr;
  stdout_buf : Buffer.t;
  stderr_buf : Buffer.t;
  mutable stdout_read_pos : int;
  mutable stderr_read_pos : int;
  mutable stdout_eof : bool;
  mutable stderr_eof : bool;
  mutable finished : bool;
}

let active_handles : (int, handle) Hashtbl.t = Hashtbl.create 32

let drain_fd fd buf eof_ref =
  if !eof_ref then ()
  else
    let tmp = Bytes.create 8192 in
    let rec loop () =
      match Unix.read fd tmp 0 8192 with
      | 0 -> eof_ref := true
      | n -> Buffer.add_subbytes buf tmp 0 n; loop ()
      | exception Unix.Unix_error ((Unix.EAGAIN | Unix.EWOULDBLOCK | Unix.EINTR), _, _) -> ()
    in
    loop ()

let close_quiet fd =
  try Unix.close fd with Unix.Unix_error _ -> ()

let resolve_prog_in_env env prog =
  if String.contains prog '/' then prog
  else
    let path_opt =
      match List.assoc_opt "PATH" env with
      | Some _ as p -> p
      | None -> Sys.getenv_opt "PATH"
    in
    match path_opt with
    | None -> prog
    | Some p ->
      let found =
        String.split_on_char ':' p
        |> List.find_map (fun dir ->
          let full = Filename.concat dir prog in
          try
            let st = Unix.stat full in
            if st.Unix.st_kind = Unix.S_REG && (st.Unix.st_perm land 0o111) <> 0 then Some full
            else None
          with Unix.Unix_error _ -> None)
      in
      Option.value found ~default:prog

let spawn ~prog ~args ~env ?cwd ?stdin () =
  let out_r, out_w = Unix.pipe ~cloexec:true () in
  let err_r, err_w = Unix.pipe ~cloexec:true () in
  Unix.set_nonblock out_r;
  Unix.set_nonblock err_r;

  let in_r, in_r_close =
    match stdin with
    | None -> Obj.magic (-1 : int), None
    | Some data ->
      let r, w = Unix.pipe ~cloexec:true () in
      let len = String.length data in
      let rec write_all off =
        if off < len then
          let n = Unix.write_substring w data off (len - off) in
          write_all (off + n)
      in
      write_all 0;
      close_quiet w;
      r, Some r
  in

  let argv = Array.of_list (prog :: args) in
  let envp = Array.of_list (List.map (fun (k, v) -> k ^ "=" ^ v) env) in

  let pid =
    let resolved_prog = resolve_prog_in_env env prog in
    try c_spawn resolved_prog argv envp cwd (in_r, out_w, err_w)
    with exn ->
      (match in_r_close with Some r -> close_quiet r | None -> ());
      close_quiet out_r; close_quiet out_w;
      close_quiet err_r; close_quiet err_w;
      raise exn
  in

  (match in_r_close with Some r -> close_quiet r | None -> ());
  close_quiet out_w;
  close_quiet err_w;

  let h = {
    pid;
    stdout_fd = out_r;
    stderr_fd = err_r;
    stdout_buf = Buffer.create 512;
    stderr_buf = Buffer.create 512;
    stdout_read_pos = 0;
    stderr_read_pos = 0;
    stdout_eof = false;
    stderr_eof = false;
    finished = false;
  } in
  Hashtbl.replace active_handles pid h;
  h

let pid h = h.pid

let drain_pipes h =
  let out_eof = ref h.stdout_eof in
  let err_eof = ref h.stderr_eof in
  drain_fd h.stdout_fd h.stdout_buf out_eof;
  drain_fd h.stderr_fd h.stderr_buf err_eof;
  h.stdout_eof <- !out_eof;
  h.stderr_eof <- !err_eof

let read_new_output h =
  drain_pipes h;
  let cur_out = Buffer.length h.stdout_buf in
  let new_out =
    if cur_out > h.stdout_read_pos then begin
      let len = cur_out - h.stdout_read_pos in
      let s = Buffer.sub h.stdout_buf h.stdout_read_pos len in
      h.stdout_read_pos <- cur_out;
      s
    end else ""
  in
  let cur_err = Buffer.length h.stderr_buf in
  let new_err =
    if cur_err > h.stderr_read_pos then begin
      let len = cur_err - h.stderr_read_pos in
      let s = Buffer.sub h.stderr_buf h.stderr_read_pos len in
      h.stderr_read_pos <- cur_err;
      s
    end else ""
  in
  (new_out, new_err)

let poll h =
  drain_pipes h;
  match c_wait4_nonblock h.pid with
  | Still_running -> None
  | Raw_exited (code, peak_rss_kb, user_ms, sys_ms) ->
    drain_pipes h;
    close_quiet h.stdout_fd;
    close_quiet h.stderr_fd;
    h.finished <- true;
    Hashtbl.remove active_handles h.pid;
    Some (Exited {
      code; peak_rss_kb; user_ms; sys_ms;
      stdout = Buffer.contents h.stdout_buf;
      stderr = Buffer.contents h.stderr_buf;
    })
  | Raw_signaled (signal, peak_rss_kb) ->
    drain_pipes h;
    close_quiet h.stdout_fd;
    close_quiet h.stderr_fd;
    h.finished <- true;
    Hashtbl.remove active_handles h.pid;
    Some (Signaled {
      signal; peak_rss_kb;
      stdout = Buffer.contents h.stdout_buf;
      stderr = Buffer.contents h.stderr_buf;
    })

let kill_pgid ?(signal = Sys.sigkill) h =
  if not h.finished then begin
    (try if h.pid > 0 then Unix.kill (-h.pid) signal with Unix.Unix_error (Unix.ESRCH, _, _) -> ());
    if signal = Sys.sigkill then begin
      let rec reap () =
        match c_wait4_nonblock h.pid with
        | Still_running -> Unix.sleepf 0.002; reap ()
        | Raw_exited _ | Raw_signaled _ -> ()
      in
      (try reap () with _ -> ());
      close_quiet h.stdout_fd;
      close_quiet h.stderr_fd;
      h.finished <- true;
      Hashtbl.remove active_handles h.pid
    end
  end

let kill_all_active () =
  let handles = Hashtbl.fold (fun _ h acc -> h :: acc) active_handles [] in
  List.iter (kill_pgid ~signal:Sys.sigkill) handles
