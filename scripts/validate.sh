#!/usr/bin/env bash
# RealityEngine_LSP standalone validation runner (RealityEngine_LSP#242).
#
# Usage:
#   scripts/validate.sh [all|r0|r1]    default: all (= r0 + r1)
set -euo pipefail

ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
cd "$ROOT"

run_r0() {
  echo "=== LSP R0: build and unit tests ==="
  make build
  make test
  echo "PASS: R0 complete"
}

run_r1() {
  echo "=== LSP R1: standalone regression corpus replay ==="
  [ -x "$ROOT/bin/reality-engine-lsp" ] || make build
  python3 "$ROOT/scripts/r1-corpus-replay.py" --self-test
  python3 "$ROOT/scripts/r1-corpus-replay.py"
  echo "PASS: R1 complete"
}

case "${1:-all}" in
  r0) run_r0 ;;
  r1) run_r1 ;;
  all)
    run_r0
    run_r1
    ;;
  *)
    echo "Usage: $0 [all|r0|r1]" >&2
    exit 2
    ;;
esac
