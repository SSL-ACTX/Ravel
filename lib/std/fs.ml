open Ravel_kernel

let rec mkdir_p dir =
  if dir = "" || dir = "." || dir = "/" then ()
  else if Sys.file_exists dir then ()
  else begin
    mkdir_p (Filename.dirname dir);
    try Unix.mkdir dir 0o755 with Unix.Unix_error (Unix.EEXIST, _, _) -> ()
  end

let write_file path content =
  mkdir_p (Filename.dirname path);
  let tmp = path ^ Printf.sprintf ".tmp.%d" (Unix.getpid ()) in
  (try
    Out_channel.with_open_bin tmp (fun oc -> output_string oc content)
  with exn ->
    (try Unix.unlink tmp with Unix.Unix_error _ -> ());
    raise exn);
  Unix.rename tmp path

let read_lines ?(trim = true) ?(skip_empty = true) ?(skip_comments = false) path =
  let raw = Effects.read_file path in
  String.split_on_char '\n' raw
  |> List.filter_map (fun line ->
    let s = if trim then String.trim line else line in
    if skip_empty && s = "" then None
    else if skip_comments && String.starts_with ~prefix:"#" (String.trim s) then None
    else Some s)

let glob ?(recursive = false) ?ext ?(exts = []) ?(exclude = []) root_dir =
  let exts =
    match ext with
    | None -> exts
    | Some e -> e :: exts
  in
  let matches_ext name =
    exts = [] || List.exists (fun e -> String.ends_with ~suffix:e name) exts
  in
  let is_excluded name full =
    List.mem name exclude || List.mem full exclude
  in
  let acc = ref [] in
  let rec walk dir =
    if Sys.file_exists dir && Sys.is_directory dir then
      Sys.readdir dir
      |> Array.to_list
      |> List.sort String.compare
      |> List.iter (fun name ->
        let full = Filename.concat dir name in
        if not (is_excluded name full) then
          match (Unix.lstat full).Unix.st_kind with
          | Unix.S_DIR -> if recursive then walk full
          | Unix.S_REG -> if matches_ext name then acc := full :: !acc
          | _ -> ()
          | exception Unix.Unix_error _ -> ())
  in
  walk root_dir;
  List.rev !acc

let subdirs ?(exclude = []) root_dir =
  if not (Sys.file_exists root_dir && Sys.is_directory root_dir) then []
  else
    Sys.readdir root_dir
    |> Array.to_list
    |> List.sort String.compare
    |> List.filter_map (fun name ->
      let full = Filename.concat root_dir name in
      if List.mem name exclude || List.mem full exclude then None
      else
        match (Unix.lstat full).Unix.st_kind with
        | Unix.S_DIR -> Some full
        | _ -> None
        | exception Unix.Unix_error _ -> None)

let glob_inputs ?(recursive = false) ?ext ?(exts = []) ?(exclude = []) root_dir =
  let exts_sig =
    match ext with
    | None -> exts
    | Some e -> e :: exts
  in
  let id =
    Printf.sprintf "fs.glob:%s:%b:%s:%s"
      root_dir recursive (String.concat "," exts_sig) (String.concat "," exclude)
  in
  let raw =
    Effects.oracle ~persist:false ~id ~input:"" (fun () ->
      glob ~recursive ?ext ~exts ~exclude root_dir |> String.concat "\000")
  in
  let paths =
    String.split_on_char '\000' raw
    |> List.filter (fun s -> s <> "")
  in
  Effects.input_files paths
