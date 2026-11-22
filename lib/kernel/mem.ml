(* lib/kernel/mem.ml *)
type config = {
  max_cpus : int;
  reserve_kb : int;
  default_mem_kb : int;
  avail_kb_fn : unit -> int;
}

let parse_kb_value line =
  let parts =
    String.split_on_char ' ' line
    |> List.filter (fun s -> s <> "")
  in
  match parts with
  | _label :: num :: _ -> int_of_string_opt num
  | _ -> None

let read_proc_meminfo_avail () =
  try
    let content = In_channel.with_open_bin "/proc/meminfo" In_channel.input_all in
    let lines = String.split_on_char '\n' content in
    let mem_avail = ref None in
    let mem_free = ref 0 in
    let cached = ref 0 in
    let buffers = ref 0 in
    List.iter (fun line ->
      if String.starts_with ~prefix:"MemAvailable:" line then
        mem_avail := parse_kb_value line
      else if String.starts_with ~prefix:"MemFree:" line then
        mem_free := Option.value (parse_kb_value line) ~default:0
      else if String.starts_with ~prefix:"Cached:" line then
        cached := Option.value (parse_kb_value line) ~default:0
      else if String.starts_with ~prefix:"Buffers:" line then
        buffers := Option.value (parse_kb_value line) ~default:0
    ) lines;
    match !mem_avail with
    | Some v -> Some v
    | None -> Some (!mem_free + !cached + !buffers)
  with _ -> None

let read_cgroup_v2_avail_kb () =
  try
    let max_s = String.trim (In_channel.with_open_bin "/sys/fs/cgroup/memory.max" In_channel.input_all) in
    if max_s = "max" then None
    else
      let max_b = Int64.of_string max_s in
      let cur_b =
        String.trim (In_channel.with_open_bin "/sys/fs/cgroup/memory.current" In_channel.input_all)
        |> Int64.of_string
      in
      let rem_kb = Int64.to_int (Int64.div (Int64.max 0L (Int64.sub max_b cur_b)) 1024L) in
      Some rem_kb
  with _ -> None

let host_available_kb () =
  let proc_kb = Option.value (read_proc_meminfo_avail ()) ~default:(4 * 1024 * 1024) in
  match read_cgroup_v2_avail_kb () with
  | None -> proc_kb
  | Some cg_kb -> min proc_kb cg_kb

let default_config () = {
  max_cpus = max 1 (Domain.recommended_domain_count ());
  reserve_kb = 192 * 1024;
  default_mem_kb = 65536;
  avail_kb_fn = host_available_kb;
}

let can_dispatch cfg ~running_count ~running_mem_kb ~predicted_kb =
  if running_count = 0 then true
  else if running_count >= cfg.max_cpus then false
  else
    let avail = cfg.avail_kb_fn () in
    let budget = max 0 (avail - cfg.reserve_kb) in
    running_mem_kb + predicted_kb <= budget
