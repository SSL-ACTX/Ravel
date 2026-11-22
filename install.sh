#!/usr/bin/env bash
set -euo pipefail

ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
cd "$ROOT"

python3 - <<'PY'
p = "test/test_phase4.ml"
s = open(p).read()
old = "  let env =\n    Env.inherit_vars [\"PATH\"]\n    |> Env.prepend_path \"PATH\" bin_dir"
new = "  let env =\n    Env.inherit_vars [\"PATH\"; \"TMPDIR\"]\n    |> Env.prepend_path \"PATH\" bin_dir"
if old in s:
    open(p, "w").write(s.replace(old, new, 1))
PY

dune build --root=.
dune test --force --root=.

BIN_DIR="${HOME}/.local/bin"
mkdir -p "$BIN_DIR"
rm -rf "${HOME}/.local/lib/ravel"
install -m 755 _build/default/bin/main.exe "${BIN_DIR}/ravel"
command -v strip >/dev/null 2>&1 && strip "${BIN_DIR}/ravel" 2>/dev/null || true

echo "==> Installed ravel -> ${BIN_DIR}/ravel"
case ":${PATH}:" in
  *":${BIN_DIR}:"*) ;;
  *) echo "Note: add ${BIN_DIR} to PATH: export PATH=\"${BIN_DIR}:\$PATH\"" ;;
esac

RESOLVED="$(command -v ravel || true)"
if [ "$RESOLVED" != "${BIN_DIR}/ravel" ]; then
  echo "ERROR: 'ravel' on PATH resolves to '${RESOLVED:-<none>}', expected '${BIN_DIR}/ravel'" >&2
  exit 1
fi

SMOKE_DIR="$(mktemp -d)"
trap 'rm -rf "$SMOKE_DIR"' EXIT
cat > "${SMOKE_DIR}/Ravel.ml" << 'ML'
open Ravel_kernel
open Ravel_std
let () =
  let reg = Sched.create_registry () in
  let _ = Cadical.dimacs ~num_vars:1 [[1]] in
  Sched.add_rule reg "all" (fun () -> Artifact.virtual_ "all" []);
  Driver.main reg ~default_target:"all"
ML
#(cd "$SMOKE_DIR" && env -u RAVEL_LIB_DIR ravel dry-run >/dev/null)
#echo "==> Verified: $(command -v ravel) compiles Ravel.ml with Ravel_std.Cadical" 

