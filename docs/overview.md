# Ravel — Architecture & Core Concepts

Ravel is a pure, content-addressed, effect-driven build orchestrator written in OCaml 5.

## How Ravel Works

1. **Direct-Style Algebraic Effects (`Effect.Deep`)**
   Build rules are standard OCaml functions—no `let*` monad plumbing and no static
   external DSL parser. When a rule performs `Effects.need`, `Effects.exec`,
   `Effects.read_file`, `Effects.oracle`, or `Effects.par`, the single-domain
   coordinator suspends the fiber, deduplicates shared DAG nodes (single-flight),
   detects cycles immediately, and resumes continuations as dependencies complete.

2. **Constructive Content-Addressed Store (`.ravel/cas/`)**
   Every build output (file or directory tree manifest) is hashed with **BLAKE3**
   and stored immutably under `.ravel/cas/<2-hex>/<62-hex>`. Workspace restoration
   uses `ioctl(FICLONE)` copy-on-write reflinks where supported, falling back to
   hardlinks or buffered copies.

3. **Crash-Safe Trace WAL & Snapshot (`.ravel/trace.log`, `.ravel/trace.snap`)**
   Each rule records its ordered observations (`Obs_file_read`, `Obs_need`,
   `Obs_need_cutoff`, `Obs_oracle`, `Obs_exec`). Frames are checksummed with a
   4-byte BLAKE3 tag; incomplete writes from crashes are automatically truncated on
   the next startup and compacted on clean exit.

4. **Early Cutoff (`need_cutoff` + `cutoff_fn`)**
   Producers can attach a `cutoff_fn` (for example hashing a `.fsti`, `.cmi`, or
   `.h` interface). Consumers calling `Effects.need_cutoff` skip rebuilding
   whenever an upstream implementation changes without altering its cutoff digest.

5. **Process Group Isolation & Memory Thermostat**
   Subprocesses launch via `posix_spawn` (or `fork`+`chdir` when `cwd` is set)
   in their own `PGID`, so signals/failures kill entire solver subprocess trees.
   Kernel `wait4` reports `ru_maxrss` per tag, and the scheduler throttles heavy
   jobs against `/proc/meminfo` (`MemAvailable`) and cgroup v2 memory limits.

6. **Standalone SDK Bootstrapping**
   `ravel` embeds `Ravel_kernel` and `Ravel_std` inside the CLI binary. If your
   system lacks `opam`, `dune`, or `ocamlfind`, `ravel` compiles the embedded SDK
   once per host `ocamlopt`/`ocamlc` version into `$XDG_CACHE_HOME/ravel/sdk/`.
