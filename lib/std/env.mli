type t = (string * string) list
type os = [ `Linux | `Android | `Macos ]

val current : unit -> t
val sanitized : ?extra_volatile:string list -> unit -> t
val with_android_libm : t -> t
val inherit_vars : string list -> t
val get : string -> t -> string option
val set : string -> string -> t -> t
val prepend_path : string -> string -> t -> t
val detect_os : unit -> os
val when_os : os -> (t -> t) -> t -> t
val require_tools : t -> string list -> (string * string) list
val capture_shell : ?id:string -> t -> string -> t
val run_capture : env:t -> ?cwd:string -> ?stdin:string -> string -> string list -> string
