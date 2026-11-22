type kind = File | Dir_tree | Virtual

type t = {
  path : string;
  kind : kind;
  content_hash : Digest.t;
  cutoff_hash : Digest.t option;
}

let of_file ?cutoff path =
  if Sys.file_exists path && not (Sys.is_directory path) then
    { path; kind = File; content_hash = Digest.file path; cutoff_hash = cutoff }
  else
    { path; kind = File; content_hash = Digest.string ("MISSING:" ^ path); cutoff_hash = cutoff }

let of_dir ?cutoff path =
  if Sys.file_exists path && Sys.is_directory path then
    { path; kind = Dir_tree; content_hash = Digest.dir_tree path; cutoff_hash = cutoff }
  else
    { path; kind = Dir_tree; content_hash = Digest.string ("MISSING_DIR:" ^ path); cutoff_hash = cutoff }

let of_path ?cutoff path =
  if Sys.is_directory path then of_dir ?cutoff path
  else of_file ?cutoff path

let virtual_ ?cutoff name deps =
  let b = Digest.Builder.create "VIRTUAL_V1" in
  Digest.Builder.add_str b name;
  Digest.Builder.add_int b (List.length deps);
  List.iter (fun (a : t) ->
    Digest.Builder.add_str b a.path;
    Digest.Builder.add_digest b a.content_hash
  ) deps;
  { path = name; kind = Virtual; content_hash = Digest.Builder.finish b; cutoff_hash = cutoff }

let effective_hash a =
  match a.cutoff_hash with
  | Some h -> h
  | None -> a.content_hash
