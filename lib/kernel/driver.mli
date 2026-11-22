val builtin_cmds : (string * string * string) list
val print_stats : ?state_dir:string -> ?limit:int -> unit -> unit
val print_gc : ?state_dir:string -> ?prune:bool -> unit -> unit
val main : Sched.registry -> default_target:string -> unit

val contains_sub : string -> string -> bool

type verbosity = Quiet | Normal | Verbose

val use_color : bool
val col_bold : string -> string
val col_dim : string -> string
val col_green : string -> string
val col_red : string -> string
val col_yellow : string -> string
val col_cyan : string -> string
val tag_run : string
val tag_ok : string
val tag_warn : string
val tag_pass : string
val tag_fail : string
val tag_hit : string
val fmt_mem_kb : int -> string
val shorten_path : string -> string

type diag_renderer = {
  diag_name : string;
  is_warning : string -> bool option;
  format_line : string -> bool -> string option option;
  render_failure : prog:string -> args:string list -> code:int -> stderr:string -> already_streamed:bool -> bool;
}

val register_diag_renderer : diag_renderer -> unit

type cmd_context = {
  reg : Sched.registry;
  config : Sched.config;
  state_dir : string;
  default_target : string;
  targets : string list;
  verbosity : verbosity;
  trace_mode : bool;
  limit : int;
  runs : int;
  strict : bool;
  deep : bool;
  queries_mode : bool;
  brittle_mode : bool;
  fail_reg : float option;
  on_event : Sched.event -> unit;
  clear_status : unit -> unit;
  flush_line_buf : unit -> unit;
}

type cli_command = {
  cmd_names : string list;
  cmd_usage : string;
  cmd_run : cmd_context -> unit;
}

val register_command : cli_command -> unit

type perf_hook = {
  on_perf_queries : cmd_context -> bool;
  on_perf_summary : state_dir:string -> target:string -> unit;
}

val register_perf_hook : perf_hook -> unit
