#!/usr/bin/env bash
# Builds and runs the FPCUnit console suite, and fails if any test fails or
# if heaptrc reports unfreed memory (it does not change the exit code itself).
#
# Usage: tests/Lazarus/run-tests.sh
# LAZBUILD overrides the lazbuild command (default: lazbuild on PATH).
set -euo pipefail

here="$(cd "$(dirname "$0")/ControlBuilder" && pwd)"
lazbuild="${LAZBUILD:-lazbuild}"

"$lazbuild" "$here/consoletestproject.lpi"

exe="$here/consoletestproject"
[ -f "$exe.exe" ] && exe="$exe.exe"

heap="$(mktemp)"
trap 'rm -f "$heap"' EXIT

status=0
"$exe" -a --format=plain 2>"$heap" || status=$?

if ! grep -q '^0 unfreed memory blocks' "$heap"; then
  echo "heaptrc reported a leak:" >&2
  cat "$heap" >&2
  exit 1
fi
echo "heaptrc: no leaks"
exit "$status"
