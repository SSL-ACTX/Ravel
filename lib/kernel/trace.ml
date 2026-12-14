(* lib/kernel/trace.ml *)
type dep_obs =
  | Obs_file_read of { path : string; hash : Digest.t }
  | Obs_need of { key : string; hash : Digest.t }
  | Obs_need_cutoff of { key : string; hash : Digest.t }
  | Obs_oracle of { id : string; input_hash : Digest.t; output_hash : Digest.t }
  | Obs_exec of { exec_key : Digest.t; peak_rss_kb : int; duration_ms : int }

type rule_record = {
  rule_key : string;
  deps : dep_obs list;
  result : Artifact.t;
  peak_rss_kb : int;
  duration_ms : int;
}

type exec_record = {
  exec_key : Digest.t;
  tag : string;
  outputs : Artifact.t list;
  peak_rss_kb : int;
  duration_ms : int;
}

type oracle_record = {
  id : string;
  input_hash : Digest.t;
  output : string;
  output_hash : Digest.t;
}

type query_stat = {
  q_name : string;
  q_index : int;
  q_status : string;
  q_ms : int;
  q_fuel : int;
  q_ifuel : int;
  q_rlimit : int;
  q_used_hints : bool;
  q_used_rlimit_milli : int;
}

type exec_queries = {
  eq_exec_key : Digest.t;
  eq_queries : query_stat list;
}

type entry =
  | Rule_entry of rule_record
  | Exec_entry of exec_record
  | Oracle_entry of oracle_record
  | Query_entry of exec_queries

type t = {
  state_dir : string;
  snap_path : string;
  log_path : string;
  rules : (string, rule_record) Hashtbl.t;
  execs : (Digest.t, exec_record) Hashtbl.t;
  oracles : (string * Digest.t, oracle_record) Hashtbl.t;
  queries : (Digest.t, query_stat list) Hashtbl.t;
  tag_rss : (string, int) Hashtbl.t;
  slot_rss : (string * string, int) Hashtbl.t;
  slot_ms : (string * string, int) Hashtbl.t;
  stale_rules : (string, unit) Hashtbl.t;
  mutable stale_dirty : bool;
  mutable log_oc : out_channel option;
  mutable log_bytes : int;
  mutable dirty : bool;
}

let magic_log = "RVLT"
let magic_snap = "RVLS"
let format_version = 1

let ensure_dir d =
  let rec mkdir_p p =
    if p = "" || p = "." || p = "/" then ()
    else if Sys.file_exists p then ()
    else begin
      mkdir_p (Filename.dirname p);
      try Unix.mkdir p 0o755 with Unix.Unix_error (Unix.EEXIST, _, _) -> ()
    end
  in
  mkdir_p d

(* --- Binary Writer --- *)
let put_u8 buf n = Buffer.add_char buf (Char.chr (n land 0xff))

let put_u16 buf n =
  let b = Bytes.create 2 in
  Bytes.set_uint16_le b 0 n;
  Buffer.add_bytes buf b

let put_u32 buf n =
  let b = Bytes.create 4 in
  Bytes.set_int32_le b 0 (Int32.of_int n);
  Buffer.add_bytes buf b

let put_str buf s =
  put_u32 buf (String.length s);
  Buffer.add_string buf s

let put_digest buf d = Buffer.add_string buf (Digest.to_raw_bytes d)

let put_artifact buf (a : Artifact.t) =
  put_str buf a.path;
  put_u8 buf (match a.kind with Artifact.File -> 0 | Artifact.Dir_tree -> 1 | Artifact.Virtual -> 2);
  put_digest buf a.content_hash;
  match a.cutoff_hash with
  | None -> put_u8 buf 0
  | Some h -> put_u8 buf 1; put_digest buf h

let put_dep_obs buf = function
  | Obs_file_read { path; hash } ->
    put_u8 buf 0; put_str buf path; put_digest buf hash
  | Obs_need { key; hash } ->
    put_u8 buf 1; put_str buf key; put_digest buf hash
  | Obs_need_cutoff { key; hash } ->
    put_u8 buf 2; put_str buf key; put_digest buf hash
  | Obs_oracle { id; input_hash; output_hash } ->
    put_u8 buf 3; put_str buf id; put_digest buf input_hash; put_digest buf output_hash
  | Obs_exec { exec_key; peak_rss_kb; duration_ms } ->
    put_u8 buf 4; put_digest buf exec_key; put_u32 buf peak_rss_kb; put_u32 buf duration_ms

let encode_entry = function
  | Rule_entry r ->
    let buf = Buffer.create 256 in
    put_u8 buf 1;
    put_str buf r.rule_key;
    put_u32 buf (List.length r.deps);
    List.iter (put_dep_obs buf) r.deps;
    put_artifact buf r.result;
    put_u32 buf r.peak_rss_kb;
    put_u32 buf r.duration_ms;
    Buffer.contents buf
  | Exec_entry e ->
    let buf = Buffer.create 128 in
    put_u8 buf 2;
    put_digest buf e.exec_key;
    put_str buf e.tag;
    put_u32 buf (List.length e.outputs);
    List.iter (put_artifact buf) e.outputs;
    put_u32 buf e.peak_rss_kb;
    put_u32 buf e.duration_ms;
    Buffer.contents buf
  | Oracle_entry o ->
    let buf = Buffer.create 128 in
    put_u8 buf 3;
    put_str buf o.id;
    put_digest buf o.input_hash;
    put_str buf o.output;
    put_digest buf o.output_hash;
    Buffer.contents buf
  | Query_entry eq ->
    let buf = Buffer.create 256 in
    put_u8 buf 5;
    put_digest buf eq.eq_exec_key;
    put_u32 buf (List.length eq.eq_queries);
    List.iter (fun q ->
      put_str buf q.q_name;
      put_u32 buf q.q_index;
      put_str buf q.q_status;
      put_u32 buf q.q_ms;
      put_u32 buf q.q_fuel;
      put_u32 buf q.q_ifuel;
      put_u32 buf (max 0 q.q_rlimit);
      put_u8 buf (if q.q_used_hints then 1 else 0);
      put_u32 buf (max 0 q.q_used_rlimit_milli)
    ) eq.eq_queries;
    Buffer.contents buf

(* --- Binary Reader --- *)
type reader = { data : string; mutable pos : int }

let rem r = String.length r.data - r.pos

let get_u8 r =
  if rem r < 1 then failwith "Trace: eof";
  let c = Char.code r.data.[r.pos] in
  r.pos <- r.pos + 1;
  c

let get_u32 r =
  if rem r < 4 then failwith "Trace: eof";
  let n = Int32.to_int (Bytes.get_int32_le (Bytes.unsafe_of_string r.data) r.pos) in
  r.pos <- r.pos + 4;
  n

let get_str r =
  let len = get_u32 r in
  if len < 0 || rem r < len then failwith "Trace: bad string len";
  let s = String.sub r.data r.pos len in
  r.pos <- r.pos + len;
  s

let get_digest r =
  if rem r < 32 then failwith "Trace: eof";
  let s = String.sub r.data r.pos 32 in
  r.pos <- r.pos + 32;
  Digest.of_raw_bytes s

let get_artifact r =
  let path = get_str r in
  let kind = match get_u8 r with 0 -> Artifact.File | 1 -> Artifact.Dir_tree | 2 -> Artifact.Virtual | _ -> failwith "Trace: bad kind" in
  let content_hash = get_digest r in
  let cutoff_hash = match get_u8 r with 0 -> None | 1 -> Some (get_digest r) | _ -> failwith "Trace: bad opt" in
  { Artifact.path; kind; content_hash; cutoff_hash }

let get_dep_obs r =
  match get_u8 r with
  | 0 -> let path = get_str r in let hash = get_digest r in Obs_file_read { path; hash }
  | 1 -> let key = get_str r in let hash = get_digest r in Obs_need { key; hash }
  | 2 -> let key = get_str r in let hash = get_digest r in Obs_need_cutoff { key; hash }
  | 3 ->
    let id = get_str r in
    let input_hash = get_digest r in
    let output_hash = get_digest r in
    Obs_oracle { id; input_hash; output_hash }
  | 4 ->
    let exec_key = get_digest r in
    let peak_rss_kb = get_u32 r in
    let duration_ms = get_u32 r in
    Obs_exec { exec_key; peak_rss_kb; duration_ms }
  | _ -> failwith "Trace: bad obs tag"

let decode_entry payload =
  let r = { data = payload; pos = 0 } in
  match get_u8 r with
  | 1 ->
    let rule_key = get_str r in
    let n = get_u32 r in
    let deps = List.init n (fun _ -> get_dep_obs r) in
    let result = get_artifact r in
    let peak_rss_kb = get_u32 r in
    let duration_ms = get_u32 r in
    if r.pos <> String.length payload then failwith "Trace: trailing rule bytes";
    Rule_entry { rule_key; deps; result; peak_rss_kb; duration_ms }
  | 2 ->
    let exec_key = get_digest r in
    let tag = get_str r in
    let n = get_u32 r in
    let outputs = List.init n (fun _ -> get_artifact r) in
    let peak_rss_kb = get_u32 r in
    let duration_ms = get_u32 r in
    if r.pos <> String.length payload then failwith "Trace: trailing exec bytes";
    Exec_entry { exec_key; tag; outputs; peak_rss_kb; duration_ms }
  | 3 ->
    let id = get_str r in
    let input_hash = get_digest r in
    let output = get_str r in
    let output_hash = get_digest r in
    if r.pos <> String.length payload then failwith "Trace: trailing oracle bytes";
    Oracle_entry { id; input_hash; output; output_hash }
  | 4 ->
    let eq_exec_key = get_digest r in
    let n = get_u32 r in
    let eq_queries = List.init n (fun _ ->
      let q_name = get_str r in
      let q_index = get_u32 r in
      let q_status = get_str r in
      let q_ms = get_u32 r in
      let q_fuel = get_u32 r in
      let q_ifuel = get_u32 r in
      let q_rlimit = get_u32 r in
      let q_used_hints = get_u8 r <> 0 in
      { q_name; q_index; q_status; q_ms; q_fuel; q_ifuel; q_rlimit; q_used_hints; q_used_rlimit_milli = 0 }
    ) in
    if r.pos <> String.length payload then failwith "Trace: trailing query bytes";
    Query_entry { eq_exec_key; eq_queries }
  | 5 ->
    let eq_exec_key = get_digest r in
    let n = get_u32 r in
    let eq_queries = List.init n (fun _ ->
      let q_name = get_str r in
      let q_index = get_u32 r in
      let q_status = get_str r in
      let q_ms = get_u32 r in
      let q_fuel = get_u32 r in
      let q_ifuel = get_u32 r in
      let q_rlimit = get_u32 r in
      let q_used_hints = get_u8 r <> 0 in
      let q_used_rlimit_milli = get_u32 r in
      { q_name; q_index; q_status; q_ms; q_fuel; q_ifuel; q_rlimit; q_used_hints; q_used_rlimit_milli }
    ) in
    if r.pos <> String.length payload then failwith "Trace: trailing query bytes";
    Query_entry { eq_exec_key; eq_queries }
  | _ -> failwith "Trace: bad entry tag"

let checksum4 payload =
  String.sub (Digest.to_raw_bytes (Digest.string payload)) 0 4

let apply_entry t = function
  | Rule_entry r -> Hashtbl.replace t.rules r.rule_key r
  | Exec_entry e ->
    Hashtbl.replace t.execs e.exec_key e;
    let prev = Option.value (Hashtbl.find_opt t.tag_rss e.tag) ~default:0 in
    if e.peak_rss_kb > prev then Hashtbl.replace t.tag_rss e.tag e.peak_rss_kb;
    let ok = String.concat "\000" (List.map (fun (a : Artifact.t) -> a.path) e.outputs) in
    if e.peak_rss_kb > 0 then Hashtbl.replace t.slot_rss (e.tag, ok) e.peak_rss_kb;
    Hashtbl.replace t.slot_ms (e.tag, ok) e.duration_ms
  | Oracle_entry o ->
    Hashtbl.replace t.oracles (o.id, o.input_hash) o
  | Query_entry eq ->
    Hashtbl.replace t.queries eq.eq_exec_key eq.eq_queries

let load_framed_file t path expected_magic =
  if not (Sys.file_exists path) then 0
  else
    let data = In_channel.with_open_bin path In_channel.input_all in
    let len = String.length data in
    if len < 6 || String.sub data 0 4 <> expected_magic then 0
    else
      let ver = Bytes.get_uint16_le (Bytes.unsafe_of_string data) 4 in
      if ver <> format_version then 0
      else
        let valid_end = ref 6 in
        let rec loop off =
          if off + 4 > len then ()
          else
            let plen = Int32.to_int (Bytes.get_int32_le (Bytes.unsafe_of_string data) off) in
            if plen <= 0 || off + 4 + plen + 4 > len then ()
            else
              let payload = String.sub data (off + 4) plen in
              let tag4 = String.sub data (off + 4 + plen) 4 in
              if tag4 <> checksum4 payload then ()
              else begin
                match decode_entry payload with
                | e ->
                  apply_entry t e;
                  valid_end := off + 4 + plen + 4;
                  loop !valid_end
                | exception _ -> ()
              end
        in
        loop 6;
        !valid_end

let write_header oc magic =
  let buf = Buffer.create 6 in
  Buffer.add_string buf magic;
  put_u16 buf format_version;
  output_string oc (Buffer.contents buf);
  flush oc

let write_frame oc entry =
  let payload = encode_entry entry in
  let buf = Buffer.create (String.length payload + 8) in
  put_u32 buf (String.length payload);
  Buffer.add_string buf payload;
  Buffer.add_string buf (checksum4 payload);
  let frame = Buffer.contents buf in
  output_string oc frame;
  flush oc;
  String.length frame

let stale_rules_path state_dir = Filename.concat state_dir "rules.stale"

let load_stale_rules state_dir tbl =
  let p = stale_rules_path state_dir in
  if Sys.file_exists p then
    try
      let data = In_channel.with_open_bin p In_channel.input_all in
      String.split_on_char '\n' data
      |> List.iter (fun line ->
        if line <> "" then Hashtbl.replace tbl line ())
    with _ -> ()

let save_stale_rules t =
  let p = stale_rules_path t.state_dir in
  if Hashtbl.length t.stale_rules = 0 then begin
    if Sys.file_exists p then (try Unix.unlink p with Unix.Unix_error _ -> ())
  end else begin
    let tmp = p ^ Printf.sprintf ".tmp.%d" (Unix.getpid ()) in
    let oc = open_out_bin tmp in
    Hashtbl.iter (fun k _ -> output_string oc k; output_char oc '\n') t.stale_rules;
    close_out oc;
    Unix.rename tmp p
  end;
  t.stale_dirty <- false

let is_rule_stale t key = Hashtbl.mem t.stale_rules key

let sync_rules_epoch t epoch =
  let epoch_path = Filename.concat t.state_dir "rules.epoch" in
  let prev =
    if Sys.file_exists epoch_path then
      Some (String.trim (In_channel.with_open_bin epoch_path In_channel.input_all))
    else None
  in
  if prev <> Some epoch then begin
    (* NOTE: Keep t.rules intact so partial builds after manifest/helper edits
       do not cause GC to prune live exec records and CAS blobs for untouched rules.
       Instead, mark existing rules as stale so they re-evaluate their rule body
       and hit the exec CAS on unchanged commands. *)
    Hashtbl.iter (fun k _ -> Hashtbl.replace t.stale_rules k ()) t.rules;
    save_stale_rules t;
    Out_channel.with_open_bin epoch_path (fun oc -> output_string oc (epoch ^ "\n"))
  end

let compact t =
  (match t.log_oc with Some oc -> close_out oc; t.log_oc <- None | None -> ());
  let tmp = t.snap_path ^ Printf.sprintf ".tmp.%d" (Unix.getpid ()) in
  let oc = open_out_bin tmp in
  write_header oc magic_snap;
  Hashtbl.iter (fun _ r -> ignore (write_frame oc (Rule_entry r))) t.rules;
  Hashtbl.iter (fun _ e -> ignore (write_frame oc (Exec_entry e))) t.execs;
  Hashtbl.iter (fun _ o -> ignore (write_frame oc (Oracle_entry o))) t.oracles;
  Hashtbl.iter (fun k qs -> ignore (write_frame oc (Query_entry { eq_exec_key = k; eq_queries = qs }))) t.queries;
  close_out oc;
  Unix.rename tmp t.snap_path;
  let log_oc = open_out_gen [Open_wronly; Open_creat; Open_trunc; Open_binary] 0o644 t.log_path in
  write_header log_oc magic_log;
  t.log_oc <- Some log_oc;
  t.log_bytes <- 6;
  t.dirty <- false;
  if t.stale_dirty then save_stale_rules t

let open_store state_dir =
  ensure_dir state_dir;
  let snap_path = Filename.concat state_dir "trace.snap" in
  let log_path = Filename.concat state_dir "trace.log" in
  let t = {
    state_dir;
    snap_path;
    log_path;
    rules = Hashtbl.create 128;
    execs = Hashtbl.create 128;
    oracles = Hashtbl.create 64;
    queries = Hashtbl.create 64;
    tag_rss = Hashtbl.create 32;
    slot_rss = Hashtbl.create 128;
    slot_ms = Hashtbl.create 128;
    stale_rules = Hashtbl.create 64;
    stale_dirty = false;
    log_oc = None;
    log_bytes = 0;
    dirty = false;
  } in
  load_stale_rules state_dir t.stale_rules;
  ignore (load_framed_file t snap_path magic_snap);
  let valid_log_end = load_framed_file t log_path magic_log in
  if valid_log_end = 0 then begin
    let oc = open_out_gen [Open_wronly; Open_creat; Open_trunc; Open_binary] 0o644 log_path in
    write_header oc magic_log;
    t.log_oc <- Some oc;
    t.log_bytes <- 6
  end else begin
    (* Truncate any partial/corrupt trailing bytes left by a crash *)
    let fd = Unix.openfile log_path [Unix.O_RDWR] 0o644 in
    Unix.ftruncate fd valid_log_end;
    Unix.close fd;
    let oc = open_out_gen [Open_wronly; Open_append; Open_binary] 0o644 log_path in
    t.log_oc <- Some oc;
    t.log_bytes <- valid_log_end
  end;
  t

let load_readonly state_dir =
  let snap_path = Filename.concat state_dir "trace.snap" in
  let log_path = Filename.concat state_dir "trace.log" in
  let t = {
    state_dir;
    snap_path;
    log_path;
    rules = Hashtbl.create 128;
    execs = Hashtbl.create 128;
    oracles = Hashtbl.create 64;
    queries = Hashtbl.create 64;
    tag_rss = Hashtbl.create 32;
    slot_rss = Hashtbl.create 128;
    slot_ms = Hashtbl.create 128;
    stale_rules = Hashtbl.create 64;
    stale_dirty = false;
    log_oc = None;
    log_bytes = 0;
    dirty = false;
  } in
  load_stale_rules state_dir t.stale_rules;
  ignore (load_framed_file t snap_path magic_snap);
  ignore (load_framed_file t log_path magic_log);
  t

let load_baseline state_dir =
  let base_path = Filename.concat state_dir "baseline.snap" in
  if not (Sys.file_exists base_path) then None
  else
    let t = {
      state_dir;
      snap_path = base_path;
      log_path = "";
      rules = Hashtbl.create 128;
      execs = Hashtbl.create 128;
      oracles = Hashtbl.create 64;
    queries = Hashtbl.create 64;
      tag_rss = Hashtbl.create 32;
    slot_rss = Hashtbl.create 128;
    slot_ms = Hashtbl.create 128;
      stale_rules = Hashtbl.create 64;
      stale_dirty = false;
      log_oc = None;
      log_bytes = 0;
      dirty = false;
    } in
    ignore (load_framed_file t base_path magic_snap);
    Some t

let save_baseline state_dir =
  let t = open_store state_dir in
  compact t;
  (match t.log_oc with Some oc -> close_out oc; t.log_oc <- None | None -> ());
  let base_path = Filename.concat state_dir "baseline.snap" in
  let data = In_channel.with_open_bin t.snap_path In_channel.input_all in
  let tmp = base_path ^ Printf.sprintf ".tmp.%d" (Unix.getpid ()) in
  Out_channel.with_open_bin tmp (fun oc -> output_string oc data);
  Unix.rename tmp base_path;
  (Hashtbl.length t.rules, Hashtbl.length t.execs)

let all_rules t = Hashtbl.fold (fun _ r acc -> r :: acc) t.rules []
let all_execs t = Hashtbl.fold (fun _ e acc -> e :: acc) t.execs []

let find_rule t key = Hashtbl.find_opt t.rules key
let find_exec t key = Hashtbl.find_opt t.execs key
let find_oracle t id input_hash = Hashtbl.find_opt t.oracles (id, input_hash)
let find_queries t key = Option.value (Hashtbl.find_opt t.queries key) ~default:[]
let peak_rss_for_tag t tag = Option.value (Hashtbl.find_opt t.tag_rss tag) ~default:0

let median_rss_for_tag t tag =
  let samples = ref [] in
  Hashtbl.iter (fun _ (e : exec_record) ->
    if e.tag = tag && e.peak_rss_kb > 0 then samples := e.peak_rss_kb :: !samples
  ) t.execs;
  match List.sort compare !samples with
  | [] -> 0
  | xs -> List.nth xs (List.length xs / 2)

let find_slot_rss t ~tag ~outputs =
  Hashtbl.find_opt t.slot_rss (tag, String.concat "\000" outputs)

let find_slot_ms t ~tag ~outputs =
  Option.value (Hashtbl.find_opt t.slot_ms (tag, String.concat "\000" outputs)) ~default:0

let compute_blevels t : (string, int) Hashtbl.t =
  let parents : (string, string list) Hashtbl.t = Hashtbl.create 64 in
  let self_ms_tbl : (string, int) Hashtbl.t = Hashtbl.create 64 in
  Hashtbl.iter (fun key (r : rule_record) ->
    let exec_sum =
      List.fold_left (fun acc -> function
        | Obs_exec { duration_ms; _ } -> acc + duration_ms
        | _ -> acc
      ) 0 r.deps
    in
    let has_child_rules =
      List.exists (function
        | Obs_need _ | Obs_need_cutoff _ -> true
        | _ -> false
      ) r.deps
    in
    let self_ms =
      if exec_sum > 0 then exec_sum
      else if has_child_rules then 0
      else r.duration_ms
    in
    Hashtbl.replace self_ms_tbl key self_ms;
    List.iter (function
      | Obs_need { key = ck; _ } | Obs_need_cutoff { key = ck; _ } ->
        let prev = Option.value (Hashtbl.find_opt parents ck) ~default:[] in
        if not (List.mem key prev) then Hashtbl.replace parents ck (key :: prev)
      | _ -> ()
    ) r.deps
  ) t.rules;
  let blevels : (string, int) Hashtbl.t = Hashtbl.create 64 in
  let rec blevel stack key =
    if List.mem key stack then 0
    else
      match Hashtbl.find_opt blevels key with
      | Some v -> v
      | None ->
        let self_ms = Option.value (Hashtbl.find_opt self_ms_tbl key) ~default:0 in
        let ps = Option.value (Hashtbl.find_opt parents key) ~default:[] in
        let max_up =
          List.fold_left (fun acc p -> max acc (blevel (key :: stack) p)) 0 ps
        in
        let v = self_ms + max_up in
        Hashtbl.replace blevels key v;
        v
  in
  Hashtbl.iter (fun key _ -> ignore (blevel [] key)) self_ms_tbl;
  blevels

let peak_rss_for_exec t ~tag ~outputs = find_slot_rss t ~tag ~outputs

let duration_for_exec t ~tag ~outputs =
  Hashtbl.find_opt t.slot_ms (tag, String.concat "\000" outputs)

let peak_rss_for_rule t key =
  match Hashtbl.find_opt t.rules key with
  | Some r -> r.peak_rss_kb
  | None -> 0


let append_entry t entry =
  apply_entry t entry;
  t.dirty <- true;
  match t.log_oc with
  | None -> ()
  | Some oc ->
    t.log_bytes <- t.log_bytes + write_frame oc entry;
    if t.log_bytes > 4 * 1024 * 1024 then compact t

let record_rule t r =
  if Hashtbl.mem t.stale_rules r.rule_key then begin
    Hashtbl.remove t.stale_rules r.rule_key;
    t.stale_dirty <- true
  end;
  append_entry t (Rule_entry r)
let record_exec t e = append_entry t (Exec_entry e)
let record_oracle t o = append_entry t (Oracle_entry o)
let record_queries t key qs = if qs <> [] then append_entry t (Query_entry { eq_exec_key = key; eq_queries = qs })

let prune_unreferenced_execs t ~keep_exec_keys =
  let keep = Hashtbl.create 64 in
  List.iter (fun k -> Hashtbl.replace keep k ()) keep_exec_keys;
  let stale =
    Hashtbl.fold (fun k _ acc -> if Hashtbl.mem keep k then acc else k :: acc) t.execs []
  in
  List.iter (Hashtbl.remove t.execs) stale;
  compact t

let close t =
  if t.dirty && t.log_bytes > 256 * 1024 then compact t
  else if t.stale_dirty then save_stale_rules t;
  match t.log_oc with
  | Some oc -> close_out oc; t.log_oc <- None
  | None -> ()


let shared_dir () =
  match Sys.getenv_opt "RAVEL_SHARED_CAS" with
  | Some ("0" | "off" | "none" | "false" | "OFF") -> None
  | Some d when d <> "" -> Some d
  | _ ->
    (match Sys.getenv_opt "XDG_CACHE_HOME" with
    | Some d when d <> "" -> Some (Filename.concat d "ravel/shared")
    | _ ->
      (match Sys.getenv_opt "HOME" with
      | Some h when h <> "" -> Some (Filename.concat h ".cache/ravel/shared")
      | _ -> None))

let shared_exec_path root key =
  let hex = Digest.to_hex key in
  let shard = String.sub hex 0 2 in
  let rest = String.sub hex 2 (String.length hex - 2) in
  Filename.concat (Filename.concat (Filename.concat root "execs") shard) rest

let shared_find_exec root shared_cas exec_key =
  let p = shared_exec_path root exec_key in
  if not (Sys.file_exists p) then None
  else
    try
      let data = In_channel.with_open_bin p In_channel.input_all in
      let len = String.length data in
      if len < 14 || String.sub data 0 4 <> "RVSE" then None
      else
        let ver = Bytes.get_uint16_le (Bytes.unsafe_of_string data) 4 in
        if ver <> format_version then None
        else
          let plen = Int32.to_int (Bytes.get_int32_le (Bytes.unsafe_of_string data) 6) in
          if plen <= 0 || 10 + plen + 4 <> len then None
          else
            let payload = String.sub data 10 plen in
            let tag4 = String.sub data (10 + plen) 4 in
            if tag4 <> checksum4 payload then None
            else
              match decode_entry payload with
              | Exec_entry e when Digest.equal e.exec_key exec_key
                               && List.for_all (Cas.has_artifact shared_cas) e.outputs ->
                Some e
              | _ -> None
    with _ -> None

let shared_store_exec root ~local_cas (e : exec_record) =
  try
    let shared_cas = Cas.create root in
    List.iter (Cas.import_artifact ~src_cas:local_cas ~dst_cas:shared_cas) e.outputs;
    let dst = shared_exec_path root e.exec_key in
    if not (Sys.file_exists dst) then begin
      ensure_dir (Filename.dirname dst);
      let payload = encode_entry (Exec_entry e) in
      let buf = Buffer.create (14 + String.length payload) in
      Buffer.add_string buf "RVSE";
      put_u16 buf format_version;
      put_u32 buf (String.length payload);
      Buffer.add_string buf payload;
      Buffer.add_string buf (checksum4 payload);
      let tmp = dst ^ Printf.sprintf ".tmp.%d" (Unix.getpid ()) in
      Out_channel.with_open_bin tmp (fun oc -> output_string oc (Buffer.contents buf));
      Unix.rename tmp dst
    end
  with _ -> ()


let shared_queries_path root key = shared_exec_path root key ^ ".q"

let shared_find_queries root exec_key =
  let p = shared_queries_path root exec_key in
  if not (Sys.file_exists p) then []
  else
    try
      let data = In_channel.with_open_bin p In_channel.input_all in
      let len = String.length data in
      if len < 14 || String.sub data 0 4 <> "RVSQ" then []
      else
        let plen = Int32.to_int (Bytes.get_int32_le (Bytes.unsafe_of_string data) 6) in
        if plen <= 0 || 10 + plen + 4 <> len then []
        else
          let payload = String.sub data 10 plen in
          let tag4 = String.sub data (10 + plen) 4 in
          if tag4 <> checksum4 payload then []
          else
            match decode_entry payload with
            | Query_entry eq when Digest.equal eq.eq_exec_key exec_key -> eq.eq_queries
            | _ -> []
    with _ -> []

let shared_store_queries root exec_key qs =
  if qs <> [] then
    try
      let dst = shared_queries_path root exec_key in
      if not (Sys.file_exists dst) then begin
        ensure_dir (Filename.dirname dst);
        let payload = encode_entry (Query_entry { eq_exec_key = exec_key; eq_queries = qs }) in
        let buf = Buffer.create (14 + String.length payload) in
        Buffer.add_string buf "RVSQ";
        put_u16 buf format_version;
        put_u32 buf (String.length payload);
        Buffer.add_string buf payload;
        Buffer.add_string buf (checksum4 payload);
        let tmp = dst ^ Printf.sprintf ".tmp.%d" (Unix.getpid ()) in
        Out_channel.with_open_bin tmp (fun oc -> output_string oc (Buffer.contents buf));
        Unix.rename tmp dst
      end
    with _ -> ()

let shared_stats root =
  let shared_cas = Cas.create root in
  let blobs, bytes = Cas.stats shared_cas in
  let execs_dir = Filename.concat root "execs" in
  let exec_cnt = ref 0 in
  if Sys.file_exists execs_dir && Sys.is_directory execs_dir then begin
    Array.iter (fun shard ->
      let sp = Filename.concat execs_dir shard in
      if Sys.is_directory sp then
        Array.iter (fun _ -> incr exec_cnt) (Sys.readdir sp)
    ) (Sys.readdir execs_dir)
  end;
  (!exec_cnt, blobs, bytes)

let shared_clean root =
  let shared_cas = Cas.create root in
  let rm_blobs = Cas.clear shared_cas in
  let execs_dir = Filename.concat root "execs" in
  let rm_execs = ref 0 in
  if Sys.file_exists execs_dir && Sys.is_directory execs_dir then begin
    Array.iter (fun shard ->
      let sp = Filename.concat execs_dir shard in
      if Sys.is_directory sp then begin
        Array.iter (fun rest ->
          let full = Filename.concat sp rest in
          (try Unix.unlink full; incr rm_execs with Unix.Unix_error _ -> ())
        ) (Sys.readdir sp);
        (try Unix.rmdir sp with Unix.Unix_error _ -> ())
      end
    ) (Sys.readdir execs_dir)
  end;
  (!rm_execs, rm_blobs)
