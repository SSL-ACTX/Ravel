# Ravel API Reference

## `Ravel_kernel`

### `Digest`
* `type t` (256-bit BLAKE3)
* `equal : t -> t -> bool`, `compare : t -> t -> int`
* `to_hex : t -> string`, `of_hex : string -> t`
* `to_raw_bytes : t -> string`, `of_raw_bytes : string -> t`
* `bytes : bytes -> t`, `string : string -> t`, `file : string -> t`, `dir_tree : string -> t`
* `Digest.Builder`: `create`, `add_str`, `add_int`, `add_digest`, `add_opt_str`, `add_str_list`, `add_kv_sorted`, `finish`

### `Artifact`
* `type kind = File | Dir_tree`
* `type t = { path : string; kind : kind; content_hash : Digest.t; cutoff_hash : Digest.t option }`
* `of_file : ?cutoff:Digest.t -> string -> t`
* `of_dir : ?cutoff:Digest.t -> string -> t`
* `of_path : ?cutoff:Digest.t -> string -> t`
* `effective_hash : t -> Digest.t`

### `Effects`
* `need : string -> Artifact.t`
* `need_cutoff : string -> Artifact.t`
* `read_file : string -> string`
* `input_file : ?cutoff:Digest.t -> string -> Artifact.t`
* `input_files : string list -> Artifact.t list`
* `exec : ?tag:string -> ?env:(string * string) list -> ?cwd:string -> ?stdin:string -> ?inputs:Artifact.t list -> ?cutoff_fn:(Artifact.t list -> Digest.t option) -> ?mem_hint_kb:int -> ?filter_out:(string -> string option) -> ?ok_codes:int list -> ?check:(code:int -> stdout:string -> stderr:string -> (unit, string) result) -> outputs:string list -> string -> string list -> Artifact.t list`
* `exec1 : ?tag:string -> ?env:(string * string) list -> ?cwd:string -> ?stdin:string -> ?inputs:Artifact.t list -> ?cutoff_fn:(Artifact.t list -> Digest.t option) -> ?mem_hint_kb:int -> ?filter_out:(string -> string option) -> ?ok_codes:int list -> ?check:(code:int -> stdout:string -> stderr:string -> (unit, string) result) -> out:string -> string -> string list -> Artifact.t`
* `exec_unit : ?tag:string -> ?env:(string * string) list -> ?cwd:string -> ?stdin:string -> ?inputs:Artifact.t list -> ?mem_hint_kb:int -> ?filter_out:(string -> string option) -> ?ok_codes:int list -> ?check:(code:int -> stdout:string -> stderr:string -> (unit, string) result) -> ?name:string -> string -> string list -> Artifact.t`
* `expect_fail : ?tag:string -> ?env:(string * string) list -> ?cwd:string -> ?stdin:string -> ?inputs:Artifact.t list -> ?mem_hint_kb:int -> ?filter_out:(string -> string option) -> ?codes:int list -> ?expect_any:string list -> ?name:string -> string -> string list -> Artifact.t`
* `oracle : ?persist:bool -> id:string -> input:string -> (unit -> string) -> string`
* `par : (unit -> 'a) list -> 'a list`
* `par_map : ('a -> 'b) -> 'a list -> 'b list`

### `Sched`
* `create_registry : unit -> registry`
* `add_rule : registry -> string -> (unit -> Artifact.t) -> unit`
* `add_matcher : registry -> (string -> (unit -> Artifact.t) option) -> unit`
* `add_oracle : registry -> string -> (string -> string) -> unit`
* `default_config : ?state_dir:string -> unit -> config`
* `run : ?config:config -> registry -> string -> run_result`

### `Handlers` & `Driver`
* `Handlers.dry_run`, `Handlers.explain_why`, `Handlers.audit`, `Handlers.dot`, `Handlers.stats`, `Handlers.gc`
* `Driver.main : Sched.registry -> default_target:string -> unit`

---

## `Ravel_std`

### `Env`
* `current : unit -> t`, `inherit_vars : string list -> t`
* `get : string -> t -> string option`, `set : string -> string -> t -> t`, `prepend_path : string -> string -> t -> t`
* `detect_os : unit -> [ `Linux | `Android | `Macos ]`, `when_os : os -> (t -> t) -> t -> t`
* `require_tools : t -> string list -> (string * string) list`
* `capture_shell : ?id:string -> t -> string -> t`
* `run_capture : env:t -> ?cwd:string -> ?stdin:string -> string -> string list -> string`

### `Cc`
* `parse_makefile_deps : string -> (string * string list) list`
* `dep_scan : ?env:Env.t -> ?cc:string -> ?cflags:string list -> string -> string list`
* `obj_path : obj_dir:string -> string -> string`
* `compile : ?env:Env.t -> ?cc:string -> ?cflags:string list -> ?tag:string -> ?mem_hint_kb:int -> ?deps:Artifact.t list -> out:string -> string -> Artifact.t`
* `compile_many : ?env:Env.t -> ?cc:string -> ?cflags:string list -> ?tag:string -> ?mem_hint_kb:int -> ?deps:Artifact.t list -> obj_dir:string -> string list -> Artifact.t list`
* `register_tree : ?rule_prefix:string -> ?env:Env.t -> ?cc:string -> ?cflags:string list -> ?tag:string -> ?mem_hint_kb:int -> ?deps:Artifact.t list -> obj_dir:string -> Sched.registry -> string list -> unit`
* `archive : ?env:Env.t -> ?ar:string -> ?tag:string -> out:string -> Artifact.t list -> Artifact.t`
* `link : ?env:Env.t -> ?cc:string -> ?ldflags:string list -> ?tag:string -> ?strip:bool -> ?mem_hint_kb:int -> ?inputs:Artifact.t list -> out:string -> Artifact.t list -> Artifact.t`

### `Ocaml`
* `ocamlfind_query`, `menhir`, `ocamllex`, `compile_opt`, `link_opt`, `archive_cmxa`

### `Fstar`
* `parse_dep_full`, `dep_full`, `check` (`.checked` with `.fsti` cutoff), `extract_ocaml`, `extract_krml`, `krml_emit_c`, `runtime_app_dir`

### `Rocq`
* `parse_coqdep`, `coqdep`, `compile`

### `Cadical`
* `type status = Sat | Unsat | Unknown of int`
* `dimacs : num_vars:int -> int list list -> string`
* `write_dimacs : path:string -> num_vars:int -> int list list -> unit`
* `solve : ?env:Env.t -> ?cadical:string -> ?flags:string list -> string -> status * string * string`
* `prove_unsat : ?env:Env.t -> ?cadical:string -> ?binary:bool -> ?flags:string list -> ?mem_hint_kb:int -> out_lrat:string -> string -> Artifact.t`
* `doctor_check`
