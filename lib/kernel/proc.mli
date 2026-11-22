(* proc.mli *)
type exit_info =
  | Exited of { code : int; peak_rss_kb : int; user_ms : int; sys_ms : int; stdout : string; stderr : string }
  | Signaled of { signal : int; peak_rss_kb : int; stdout : string; stderr : string }

type handle

val spawn :
  prog:string ->
  args:string list ->
  env:(string * string) list ->
  ?cwd:string ->
  ?stdin:string ->
  unit ->
  handle

val pid : handle -> int
val poll : handle -> exit_info option
val read_new_output : handle -> string * string
val kill_pgid : ?signal:int -> handle -> unit
val kill_all_active : unit -> unit
val pid_alive : int -> bool
val ficlone : Unix.file_descr -> Unix.file_descr -> bool
val term_width : unit -> int
val resolve_prog_in_env : (string * string) list -> string -> string
