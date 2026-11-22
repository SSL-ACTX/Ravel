(* lib/kernel/cas.mli *)
type t

val create : string -> t
val root : t -> string
val has_blob : t -> Digest.t -> bool
val has_artifact : t -> Artifact.t -> bool
val store_artifact : t -> Artifact.t -> unit
val materialize_artifact : t -> Artifact.t -> unit
val import_artifact : src_cas:t -> dst_cas:t -> Artifact.t -> unit
val stats : t -> int * int
val clear : t -> int
val all_referenced_hashes : t -> Artifact.t list -> Digest.t list
val gc : t -> keep_hashes:Digest.t list -> prune:bool -> int * int * int * int
val verify_blobs : t -> int * (string * string) list
