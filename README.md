# Ravel

A content-addressed, effect-driven build system implemented in OCaml 5.

Build rules in Ravel are written directly in OCaml in `Ravel.ml` using direct-style algebraic effects (`Effect.Deep`), avoiding monad transformers (`let*`) and domain-specific build languages.

## Features

- **Direct-Style Algebraic Effects**: Rules are standard OCaml functions performing operations (`need`, `exec`, `read_file`, `oracle`, `par`). Suspended fibers are scheduled by a single-domain coordinator with cycle detection and DAG deduplication.
- **Content-Addressed Storage (CAS)**: Immutable build artifacts are hashed using BLAKE3 and persisted under `.ravel/cas/`. Workspace files are materialized via copy-on-write reflinks (`ioctl(FICLONE)`) where supported, falling back to hardlinks or copies.
- **Early Cutoff**: Rules can define custom cutoff digests (e.g., interface files such as `.cmi`, `.fsti`, `.h`). Downstream targets skip execution if upstream interface digests remain unchanged.
- **Process Isolation & Resource Awareness**: Subprocesses run in dedicated process groups (`PGID`). Ravel monitors memory via `wait4` (`ru_maxrss`), `/proc/meminfo`, and cgroup v2 limits to throttle concurrent workloads.
- **Crash-Resistant Execution Trace**: Write-ahead logging (`.ravel/trace.log`) records checksummed observations, handling truncation on recovery and compacting on clean exit.
- **Embedded SDK**: Self-contained runtime bundling `Ravel_kernel` and `Ravel_std`, allowing `Ravel.ml` compilation without external package manager dependencies.

## Requirements

- OCaml >= 5.0
- Dune >= 3.11
- C compiler (e.g., `gcc` or `clang`)

## Installation

### From Source

```sh
dune build
dune install
```

Alternatively, use the provided installation script to install to `~/.local/bin`:

```sh
./install.sh
```

## Quick Start

### 1. Initialize a Project

Initialize a starter `Ravel.ml` in your project directory:

```sh
ravel init
```

### 2. Define Build Rules

Define targets and dependencies in `Ravel.ml`:

```ocaml
open Ravel_kernel
open Ravel_std

let () =
  let reg = Sched.create_registry () in
  let env = Env.inherit_vars ["PATH"] in

  Sched.add_rule reg "all" (fun () ->
    let input = Artifact.of_file "src/main.c" in
    Cc.compile ~env ~cflags:["-O2"] ~out:"dist/main.o" "src/main.c"
  );

  Driver.main reg ~default_target:"all"
```

### 3. Build

```sh
ravel build
```

## CLI Reference

```
Usage: ravel <command> [options] [args...]

Project Commands (requires Ravel.ml):
  build [target]     Build target incrementally (default)
  test [filter]      Run project tests or filtered tests matching name/tag
  watch [target]     Watch audited dependencies and rebuild on change
  dry-run [target]   Show planned commands without execution
  why [target]       Explain invalidation reasons for a target
  audit [target]     Inspect reachable rules, files, tools, and variables
  graph [target]     Generate Graphviz DOT representation
  stats              Display execution metrics and CAS storage usage
  gc [--prune]       Inspect or clean unreferenced CAS objects

General Commands:
  init               Generate starter Ravel.ml
  docs [topic]       Display reference documentation
  clean [--all]      Remove driver binary or entire .ravel state
  version            Print version information
```

## Documentation

Comprehensive architecture guides and examples are accessible via the CLI:

```sh
ravel docs
ravel docs guide
ravel docs examples
```

Detailed documents are also available under [docs/](docs/).

## License

This project is licensed under the Mozilla Public License Version 2.0. See the [LICENSE](LICENSE) file for details.
