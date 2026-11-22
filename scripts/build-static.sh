#!/usr/bin/env bash
set -euo pipefail

ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
cd "$ROOT"

OUT_BIN="${1:-dist/ravel-static}"
mkdir -p "$(dirname "$OUT_BIN")"

echo "==> Checking OCaml compiler: $(ocamlopt -config | grep -E "^(version|architecture|system|c_compiler):")"
if dune build --profile=static --root=. bin/main.exe; then
  install -m 755 _build/static/bin/main.exe "$OUT_BIN"
  echo "==> Built static binary: $OUT_BIN"
  if command -v file >/dev/null 2>&1; then
    file "$OUT_BIN"
  fi
  if command -v ldd >/dev/null 2>&1; then
    ldd "$OUT_BIN" 2>&1 || true
  fi
else
  echo ""
  echo "[!] Static linking failed in current OCaml switch."
  echo "    On glibc or Termux Bionic, create a musl static opam switch (e.g. ocaml-option-musl + ocaml-option-static)"
  echo "    or build inside Alpine Linux: docker run --rm -v \"\$PWD:/src\" -w /src ocaml/opam:alpine dune build --profile=static bin/main.exe"
  exit 1
fi
