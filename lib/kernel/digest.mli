(* digest.mli *)
type t

val equal : t -> t -> bool
val compare : t -> t -> int
val to_hex : t -> string
val of_hex : string -> t
val to_raw_bytes : t -> string
val of_raw_bytes : string -> t

val bytes : bytes -> t
val string : string -> t
val file : string -> t
val dir_tree : string -> t
val with_stat_cache : state_dir:string -> (unit -> 'a) -> 'a

module Builder : sig
  type builder
  val create : string -> builder
  val add_str : builder -> string -> unit
  val add_int : builder -> int -> unit
  val add_digest : builder -> t -> unit
  val add_opt_str : builder -> string option -> unit
  val add_str_list : builder -> string list -> unit
  val add_kv_sorted : builder -> (string * string) list -> unit
  val finish : builder -> t
end
