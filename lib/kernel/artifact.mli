type kind = File | Dir_tree | Virtual

type t = {
  path : string;
  kind : kind;
  content_hash : Digest.t;
  cutoff_hash : Digest.t option;
}

val of_file : ?cutoff:Digest.t -> string -> t
val of_dir : ?cutoff:Digest.t -> string -> t
val of_path : ?cutoff:Digest.t -> string -> t
val virtual_ : ?cutoff:Digest.t -> string -> t list -> t
val effective_hash : t -> Digest.t
