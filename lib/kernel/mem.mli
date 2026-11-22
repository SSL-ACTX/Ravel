(* lib/kernel/mem.mli *)
type config = {
  max_cpus : int;
  reserve_kb : int;
  default_mem_kb : int;
  avail_kb_fn : unit -> int;
}

val default_config : unit -> config
val host_available_kb : unit -> int
val can_dispatch : config -> running_count:int -> running_mem_kb:int -> predicted_kb:int -> bool
