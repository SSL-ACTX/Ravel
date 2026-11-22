external blake3_bytes : bytes -> string = "ravel_blake3_bytes"
external blake3_file : string -> string = "ravel_blake3_file"

type t = string (* 32 raw bytes *)

let equal = String.equal
let compare = String.compare
let to_raw_bytes t = t

let of_raw_bytes s =
  if String.length s <> 32 then invalid_arg "Digest.of_raw_bytes: expected 32 bytes";
  s

let to_hex t =
  let buf = Buffer.create 64 in
  String.iter (fun c -> Buffer.add_string buf (Printf.sprintf "%02x" (Char.code c))) t;
  Buffer.contents buf

let of_hex s =
  if String.length s <> 64 then invalid_arg "Digest.of_hex: expected 64 hex chars";
  String.init 32 (fun i ->
    let byte = int_of_string ("0x" ^ String.sub s (i * 2) 2) in
    Char.chr byte)

let bytes b = blake3_bytes b
let string s = blake3_bytes (Bytes.unsafe_of_string s)

type stat_entry = {
  dev : int;
  ino : int;
  size : int;
  mtime : float;
  digest : t;
}

type stat_cache = {
  entries : (string, stat_entry) Hashtbl.t;
  mutable dirty : bool;
}

let active_stat_cache : stat_cache option ref = ref None

let is_racy now mtime =
  let dt = abs_float (now -. mtime) in
  dt < 0.05 || (Float.is_integer mtime && dt < 2.0)

let file path =
  match !active_stat_cache with
  | None -> blake3_file path
  | Some sc ->
    (match Unix.stat path with
    | exception Unix.Unix_error _ -> blake3_file path
    | st ->
      let now = Unix.gettimeofday () in
      let hit =
        match Hashtbl.find_opt sc.entries path with
        | Some e
          when e.dev = st.Unix.st_dev
            && e.ino = st.Unix.st_ino
            && e.size = st.Unix.st_size
            && e.mtime = st.Unix.st_mtime
            && not (is_racy now st.Unix.st_mtime) -> Some e.digest
        | _ -> None
      in
      match hit with
      | Some d -> d
      | None ->
        let d = blake3_file path in
        if not (is_racy now st.Unix.st_mtime) then begin
          Hashtbl.replace sc.entries path {
            dev = st.Unix.st_dev;
            ino = st.Unix.st_ino;
            size = st.Unix.st_size;
            mtime = st.Unix.st_mtime;
            digest = d;
          };
          sc.dirty <- true
        end;
        d)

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

let load_stat_cache path =
  let tbl = Hashtbl.create 256 in
  (if Sys.file_exists path then
    try
      let data = In_channel.with_open_bin path In_channel.input_all in
      let len = String.length data in
      if len >= 10 && String.sub data 0 4 = "RVSC" then begin
        let b = Bytes.unsafe_of_string data in
        let ver = Bytes.get_uint16_le b 4 in
        if ver = 1 then begin
          let count = Int32.to_int (Bytes.get_int32_le b 6) in
          let pos = ref 10 in
          for _ = 1 to count do
            if !pos + 4 <= len then begin
              let plen = Int32.to_int (Bytes.get_int32_le b !pos) in
              pos := !pos + 4;
              if plen >= 0 && !pos + plen + 64 <= len then begin
                let p = String.sub data !pos plen in
                pos := !pos + plen;
                let dev = Int64.to_int (Bytes.get_int64_le b !pos) in
                let ino = Int64.to_int (Bytes.get_int64_le b (!pos + 8)) in
                let size = Int64.to_int (Bytes.get_int64_le b (!pos + 16)) in
                let mtime = Int64.float_of_bits (Bytes.get_int64_le b (!pos + 24)) in
                let digest = String.sub data (!pos + 32) 32 in
                pos := !pos + 64;
                Hashtbl.replace tbl p { dev; ino; size; mtime; digest }
              end else pos := len + 1
            end
          done
        end
      end
    with _ -> ());
  { entries = tbl; dirty = false }

let save_stat_cache path sc =
  if sc.dirty then begin
    ensure_dir (Filename.dirname path);
    let tmp = path ^ Printf.sprintf ".tmp.%d" (Unix.getpid ()) in
    let buf = Buffer.create (10 + Hashtbl.length sc.entries * 96) in
    let add_u16 n =
      let b = Bytes.create 2 in
      Bytes.set_uint16_le b 0 n;
      Buffer.add_bytes buf b
    in
    let add_u32 n =
      let b = Bytes.create 4 in
      Bytes.set_int32_le b 0 (Int32.of_int n);
      Buffer.add_bytes buf b
    in
    let add_i64 n =
      let b = Bytes.create 8 in
      Bytes.set_int64_le b 0 n;
      Buffer.add_bytes buf b
    in
    Buffer.add_string buf "RVSC";
    add_u16 1;
    add_u32 (Hashtbl.length sc.entries);
    Hashtbl.iter (fun p e ->
      add_u32 (String.length p);
      Buffer.add_string buf p;
      add_i64 (Int64.of_int e.dev);
      add_i64 (Int64.of_int e.ino);
      add_i64 (Int64.of_int e.size);
      add_i64 (Int64.bits_of_float e.mtime);
      Buffer.add_string buf e.digest
    ) sc.entries;
    Out_channel.with_open_bin tmp (fun oc -> output_string oc (Buffer.contents buf));
    Unix.rename tmp path;
    sc.dirty <- false
  end

let with_stat_cache ~state_dir fn =
  let prev = !active_stat_cache in
  let cache_path = Filename.concat state_dir "stat.cache" in
  let sc = load_stat_cache cache_path in
  active_stat_cache := Some sc;
  Fun.protect
    ~finally:(fun () ->
      (try save_stat_cache cache_path sc with _ -> ());
      active_stat_cache := prev)
    fn

module Builder = struct
  type builder = Buffer.t

  let create tag =
    let b = Buffer.create 256 in
    Buffer.add_string b tag;
    Buffer.add_char b '\000';
    b

  let add_int b n =
    let s = Bytes.create 8 in
    Bytes.set_int64_le s 0 (Int64.of_int n);
    Buffer.add_bytes b s

  let add_str b s =
    add_int b (String.length s);
    Buffer.add_string b s

  let add_digest b d =
    Buffer.add_string b d

  let add_opt_str b = function
    | None -> Buffer.add_char b '\000'
    | Some s -> Buffer.add_char b '\001'; add_str b s

  let add_str_list b xs =
    add_int b (List.length xs);
    List.iter (add_str b) xs

  let add_kv_sorted b kvs =
    let sorted = List.sort (fun (a, _) (c, _) -> String.compare a c) kvs in
    add_int b (List.length sorted);
    List.iter (fun (k, v) -> add_str b k; add_str b v) sorted

  let finish b = blake3_bytes (Buffer.to_bytes b)
end

let dir_tree root =
  let b = Builder.create "DIR" in
  let rec walk rel_prefix abs_dir =
    let entries = Sys.readdir abs_dir |> Array.to_list |> List.sort String.compare in
    List.iter (fun name ->
      let rel = if rel_prefix = "" then name else rel_prefix ^ "/" ^ name in
      let full = Filename.concat abs_dir name in
      let st = Unix.lstat full in
      match st.Unix.st_kind with
      | Unix.S_DIR ->
        Builder.add_str b ("D:" ^ rel);
        walk rel full
      | Unix.S_REG ->
        Builder.add_str b ("F:" ^ rel);
        Builder.add_int b st.Unix.st_perm;
        Builder.add_digest b (file full)
      | Unix.S_LNK ->
        Builder.add_str b ("L:" ^ rel);
        Builder.add_str b (Unix.readlink full)
      | _ -> ()
    ) entries
  in
  walk "" root;
  Builder.finish b
