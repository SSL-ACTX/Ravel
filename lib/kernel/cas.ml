(* lib/kernel/cas.ml *)
type t = { cas_dir : string }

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

let create state_dir =
  let cas_dir = Filename.concat state_dir "cas" in
  ensure_dir cas_dir;
  { cas_dir }

let root t = t.cas_dir

let blob_path t hash =
  let hex = Digest.to_hex hash in
  let shard = String.sub hex 0 2 in
  let rest = String.sub hex 2 (String.length hex - 2) in
  Filename.concat (Filename.concat t.cas_dir shard) rest

let has_blob t hash = Sys.file_exists (blob_path t hash)

let copy_fd src_fd dst_fd =
  let buf = Bytes.create 65536 in
  let rec loop () =
    let n = Unix.read src_fd buf 0 65536 in
    if n > 0 then begin
      let rec write_all off rem =
        if rem > 0 then
          let w = Unix.write dst_fd buf off rem in
          write_all (off + w) (rem - w)
      in
      write_all 0 n;
      loop ()
    end
  in
  loop ()

let store_bytes_as_blob t hash data =
  let dst = blob_path t hash in
  if not (Sys.file_exists dst) then begin
    ensure_dir (Filename.dirname dst);
    let tmp = dst ^ Printf.sprintf ".tmp.%d" (Unix.getpid ()) in
    let fd = Unix.openfile tmp [Unix.O_WRONLY; Unix.O_CREAT; Unix.O_TRUNC] 0o444 in
    (try
      let len = String.length data in
      let rec write_all off =
        if off < len then
          let n = Unix.write_substring fd data off (len - off) in
          write_all (off + n)
      in
      write_all 0;
      Unix.close fd
    with exn ->
      (try Unix.close fd with _ -> ());
      (try Unix.unlink tmp with _ -> ());
      raise exn);
    Unix.rename tmp dst
  end

let store_file_blob t src_path hash =
  let dst = blob_path t hash in
  if not (Sys.file_exists dst) then begin
    ensure_dir (Filename.dirname dst);
    let tmp = dst ^ Printf.sprintf ".tmp.%d" (Unix.getpid ()) in
    let src_fd = Unix.openfile src_path [Unix.O_RDONLY] 0 in
    let dst_fd = Unix.openfile tmp [Unix.O_WRONLY; Unix.O_CREAT; Unix.O_TRUNC] 0o444 in
    (try
      if not (Proc.ficlone src_fd dst_fd) then copy_fd src_fd dst_fd;
      Unix.close src_fd;
      Unix.close dst_fd
    with exn ->
      (try Unix.close src_fd with _ -> ());
      (try Unix.close dst_fd with _ -> ());
      (try Unix.unlink tmp with _ -> ());
      raise exn);
    Unix.rename tmp dst
  end

let materialize_file_blob t hash dst perm =
  if Sys.file_exists dst && not (Sys.is_directory dst) && Digest.file dst = hash then ()
  else begin
    ensure_dir (Filename.dirname dst);
    (try Unix.unlink dst with Unix.Unix_error _ -> ());
    let src = blob_path t hash in
    (* Prefer CoW reflink for independent workspace file; fallback to hardlink or copy *)
    let src_fd = Unix.openfile src [Unix.O_RDONLY] 0 in
    let dst_fd = Unix.openfile dst [Unix.O_WRONLY; Unix.O_CREAT; Unix.O_TRUNC] perm in
    let cloned =
      try Proc.ficlone src_fd dst_fd
      with _ -> false
    in
    Unix.close src_fd;
    Unix.close dst_fd;
    if not cloned then begin
      (try Unix.unlink dst with Unix.Unix_error _ -> ());
      try
        Unix.link src dst
      with Unix.Unix_error _ ->
        let sfd = Unix.openfile src [Unix.O_RDONLY] 0 in
        let dfd = Unix.openfile dst [Unix.O_WRONLY; Unix.O_CREAT; Unix.O_TRUNC] perm in
        (try copy_fd sfd dfd; Unix.close sfd; Unix.close dfd
         with exn -> Unix.close sfd; Unix.close dfd; raise exn)
    end;
    let now = Unix.gettimeofday () in
    (try Unix.utimes dst now now with Unix.Unix_error _ -> ())
  end

(* Directory manifest format:
   "RVDR" (4) + count (u32) + entries:
     kind (u8: 0=Dir, 1=File, 2=Symlink)
     rel_path (u32 len + bytes)
     perm (u32, for File)
     payload (32B digest for File; u32+bytes target for Symlink) *)
let encode_dir_manifest t root_dir =
  let entries = ref [] in
  let rec walk rel_prefix abs_dir =
    let names = Sys.readdir abs_dir |> Array.to_list |> List.sort String.compare in
    List.iter (fun name ->
      let rel = if rel_prefix = "" then name else rel_prefix ^ "/" ^ name in
      let full = Filename.concat abs_dir name in
      let st = Unix.lstat full in
      match st.Unix.st_kind with
      | Unix.S_DIR ->
        entries := (`Dir rel) :: !entries;
        walk rel full
      | Unix.S_REG ->
        let h = Digest.file full in
        store_file_blob t full h;
        entries := (`File (rel, st.Unix.st_perm, h)) :: !entries
      | Unix.S_LNK ->
        let target = Unix.readlink full in
        entries := (`Link (rel, target)) :: !entries
      | _ -> ()
    ) names
  in
  walk "" root_dir;
  let items = List.rev !entries in
  let buf = Buffer.create 256 in
  let add_u32 n =
    let b = Bytes.create 4 in
    Bytes.set_int32_le b 0 (Int32.of_int n);
    Buffer.add_bytes buf b
  in
  let add_str s = add_u32 (String.length s); Buffer.add_string buf s in
  Buffer.add_string buf "RVDR";
  add_u32 (List.length items);
  List.iter (function
    | `Dir rel ->
      Buffer.add_char buf '\000';
      add_str rel
    | `File (rel, perm, h) ->
      Buffer.add_char buf '\001';
      add_str rel;
      add_u32 perm;
      Buffer.add_string buf (Digest.to_raw_bytes h)
    | `Link (rel, target) ->
      Buffer.add_char buf '\002';
      add_str rel;
      add_str target
  ) items;
  Buffer.contents buf

let decode_dir_manifest raw =
  if String.length raw < 8 || String.sub raw 0 4 <> "RVDR" then
    failwith "Cas: corrupt directory manifest";
  let get_u32 off = Int32.to_int (Bytes.get_int32_le (Bytes.unsafe_of_string raw) off) in
  let count = get_u32 4 in
  let pos = ref 8 in
  let read_str () =
    let len = get_u32 !pos in
    pos := !pos + 4;
    let s = String.sub raw !pos len in
    pos := !pos + len;
    s
  in
  List.init count (fun _ ->
    let tag = Char.code raw.[!pos] in
    incr pos;
    match tag with
    | 0 -> `Dir (read_str ())
    | 1 ->
      let rel = read_str () in
      let perm = get_u32 !pos in
      pos := !pos + 4;
      let h = Digest.of_raw_bytes (String.sub raw !pos 32) in
      pos := !pos + 32;
      `File (rel, perm, h)
    | 2 ->
      let rel = read_str () in
      let target = read_str () in
      `Link (rel, target)
    | _ -> failwith "Cas: unknown dir manifest tag")

let store_artifact t (a : Artifact.t) =
  match a.kind with
  | Artifact.File -> store_file_blob t a.path a.content_hash
  | Artifact.Virtual -> ()
  | Artifact.Dir_tree ->
    let manifest = encode_dir_manifest t a.path in
    store_bytes_as_blob t a.content_hash manifest

let has_artifact t (a : Artifact.t) =
  match a.kind with
  | Artifact.File -> has_blob t a.content_hash
  | Artifact.Virtual -> true
  | Artifact.Dir_tree ->
    if not (has_blob t a.content_hash) then false
    else
      let raw = In_channel.with_open_bin (blob_path t a.content_hash) In_channel.input_all in
      let entries = decode_dir_manifest raw in
      List.for_all (function
        | `File (_, _, h) -> has_blob t h
        | `Dir _ | `Link _ -> true
      ) entries

let materialize_artifact t (a : Artifact.t) =
  match a.kind with
  | Artifact.File -> materialize_file_blob t a.content_hash a.path 0o644
  | Artifact.Virtual -> ()
  | Artifact.Dir_tree ->
    (try
      if (Unix.lstat a.path).Unix.st_kind <> Unix.S_DIR then
        Unix.unlink a.path
    with Unix.Unix_error _ -> ());
    let raw = In_channel.with_open_bin (blob_path t a.content_hash) In_channel.input_all in
    let entries = decode_dir_manifest raw in
    let manifest_tbl = Hashtbl.create 32 in
    List.iter (function
      | `Dir rel | `File (rel, _, _) | `Link (rel, _) -> Hashtbl.replace manifest_tbl rel ()
    ) entries;
    if Sys.file_exists a.path && Sys.is_directory a.path then begin
      let rec purge rel_prefix abs_dir =
        Array.iter (fun name ->
          let rel = if rel_prefix = "" then name else rel_prefix ^ "/" ^ name in
          let full = Filename.concat abs_dir name in
          if not (Hashtbl.mem manifest_tbl rel) then begin
            if Sys.is_directory full then begin
              purge rel full;
              (try Unix.rmdir full with _ -> ())
            end else
              (try Unix.unlink full with _ -> ())
          end else if Sys.is_directory full then
            purge rel full
        ) (Sys.readdir abs_dir)
      in
      purge "" a.path
    end;
    ensure_dir a.path;
    List.iter (function
      | `Dir rel -> ensure_dir (Filename.concat a.path rel)
      | `File (rel, perm, h) ->
        materialize_file_blob t h (Filename.concat a.path rel) perm
      | `Link (rel, target) ->
        let dst = Filename.concat a.path rel in
        ensure_dir (Filename.dirname dst);
        (try Unix.unlink dst with Unix.Unix_error _ -> ());
        Unix.symlink target dst
    ) entries

let all_referenced_hashes t arts =
  let acc = ref [] in
  List.iter (fun (a : Artifact.t) ->
    if a.kind <> Artifact.Virtual then acc := a.content_hash :: !acc;
    if a.kind = Artifact.Dir_tree && has_blob t a.content_hash then begin
      let raw = In_channel.with_open_bin (blob_path t a.content_hash) In_channel.input_all in
      List.iter (function
        | `File (_, _, h) -> acc := h :: !acc
        | `Dir _ | `Link _ -> ()
      ) (decode_dir_manifest raw)
    end
  ) arts;
  !acc


let gc t ~keep_hashes ~prune =
  let keep = Hashtbl.create 128 in
  List.iter (fun h -> Hashtbl.replace keep (Digest.to_hex h) ()) keep_hashes;
  let live_count = ref 0 in
  let live_bytes = ref 0 in
  let dead_count = ref 0 in
  let dead_bytes = ref 0 in
  if Sys.file_exists t.cas_dir && Sys.is_directory t.cas_dir then begin
    Array.iter (fun shard ->
      let shard_path = Filename.concat t.cas_dir shard in
      if Sys.is_directory shard_path then
        Array.iter (fun rest ->
          let hex = shard ^ rest in
          let full = Filename.concat shard_path rest in
          let st = Unix.lstat full in
          if st.Unix.st_kind = Unix.S_REG then begin
            let sz = st.Unix.st_size in
            if Hashtbl.mem keep hex then begin
              incr live_count;
              live_bytes := !live_bytes + sz
            end else begin
              incr dead_count;
              dead_bytes := !dead_bytes + sz;
              if prune then (try Unix.unlink full with Unix.Unix_error _ -> ())
            end
          end
        ) (Sys.readdir shard_path)
    ) (Sys.readdir t.cas_dir)
  end;
  (!live_count, !live_bytes, !dead_count, !dead_bytes)


let import_blob ~src_cas ~dst_cas hash =
  if not (has_blob dst_cas hash) && has_blob src_cas hash then begin
    let src = blob_path src_cas hash in
    let dst = blob_path dst_cas hash in
    ensure_dir (Filename.dirname dst);
    let tmp = dst ^ Printf.sprintf ".tmp.%d" (Unix.getpid ()) in
    let copied = ref false in
    (try
      let src_fd = Unix.openfile src [Unix.O_RDONLY] 0 in
      let dst_fd = Unix.openfile tmp [Unix.O_WRONLY; Unix.O_CREAT; Unix.O_TRUNC] 0o444 in
      (try
        if not (Proc.ficlone src_fd dst_fd) then copy_fd src_fd dst_fd;
        copied := true;
        Unix.close src_fd;
        Unix.close dst_fd
      with exn ->
        (try Unix.close src_fd with _ -> ());
        (try Unix.close dst_fd with _ -> ());
        raise exn)
    with exn ->
      (try Unix.unlink tmp with _ -> ());
      raise exn);
    if !copied then Unix.rename tmp dst
  end

let import_artifact ~src_cas ~dst_cas (a : Artifact.t) =
  match a.kind with
  | Artifact.Virtual -> ()
  | Artifact.File -> import_blob ~src_cas ~dst_cas a.content_hash
  | Artifact.Dir_tree ->
    import_blob ~src_cas ~dst_cas a.content_hash;
    if has_blob dst_cas a.content_hash then begin
      let raw = In_channel.with_open_bin (blob_path dst_cas a.content_hash) In_channel.input_all in
      List.iter (function
        | `File (_, _, h) -> import_blob ~src_cas ~dst_cas h
        | `Dir _ | `Link _ -> ()
      ) (decode_dir_manifest raw)
    end

let stats t =
  let count = ref 0 in
  let bytes = ref 0 in
  if Sys.file_exists t.cas_dir && Sys.is_directory t.cas_dir then begin
    Array.iter (fun shard ->
      let sp = Filename.concat t.cas_dir shard in
      if Sys.is_directory sp then
        Array.iter (fun rest ->
          let full = Filename.concat sp rest in
          try
            let st = Unix.lstat full in
            if st.Unix.st_kind = Unix.S_REG then begin
              incr count;
              bytes := !bytes + st.Unix.st_size
            end
          with Unix.Unix_error _ -> ()
        ) (Sys.readdir sp)
    ) (Sys.readdir t.cas_dir)
  end;
  (!count, !bytes)

let verify_blobs t =
  let checked = ref 0 in
  let bad = ref [] in
  if Sys.file_exists t.cas_dir && Sys.is_directory t.cas_dir then begin
    Array.iter (fun shard ->
      let sp = Filename.concat t.cas_dir shard in
      if Sys.is_directory sp then
        Array.iter (fun rest ->
          let full = Filename.concat sp rest in
          try
            let st = Unix.lstat full in
            if st.Unix.st_kind = Unix.S_REG && String.length shard = 2 && String.length rest = 62 then begin
              incr checked;
              let expected = shard ^ rest in
              let actual = Digest.to_hex (Digest.file full) in
              if not (String.equal expected actual) then
                bad := (expected, actual) :: !bad
            end
          with Unix.Unix_error _ -> ()
        ) (Sys.readdir sp)
    ) (Sys.readdir t.cas_dir)
  end;
  (!checked, List.rev !bad)

let clear t =
  let removed = ref 0 in
  if Sys.file_exists t.cas_dir && Sys.is_directory t.cas_dir then begin
    Array.iter (fun shard ->
      let sp = Filename.concat t.cas_dir shard in
      if Sys.is_directory sp then begin
        Array.iter (fun rest ->
          let full = Filename.concat sp rest in
          (try Unix.unlink full; incr removed with Unix.Unix_error _ -> ())
        ) (Sys.readdir sp);
        (try Unix.rmdir sp with Unix.Unix_error _ -> ())
      end
    ) (Sys.readdir t.cas_dir)
  end;
  !removed
