#!/usr/bin/env bash
# Builds and runs the FPCUnit console suite, and fails if any test fails or
# if heaptrc reports unfreed memory (it does not change the exit code itself).
#
# Usage: tests/Lazarus/run-tests.sh
# LAZBUILD overrides the lazbuild command (default: lazbuild on PATH).
# On Linux, run it under a display: xvfb-run -a tests/Lazarus/run-tests.sh
set -euo pipefail

cd "$(dirname "$0")/ControlBuilder"
lazbuild="${LAZBUILD:-lazbuild}"

"$lazbuild" consoletestproject.lpi

case "$(uname -s)" in
  MINGW*|MSYS*|CYGWIN*) exe=./consoletestproject.exe ;;
  *) exe=./consoletestproject ;;
esac

# The report goes to a file: on Linux, with the LCL loaded, heaptrc writes
# nothing to stderr. A relative path reads the same on Windows and Linux.
heap=heaptrc.log
rm -f "$heap"

status=0
HEAPTRC="log=$heap" "$exe" -a --format=plain || status=$?

if [ ! -f "$heap" ]; then
  echo "heaptrc wrote no report to $heap (is UseHeaptrc on in the .lpi?)" >&2
  exit 1
fi
if ! grep -q '^0 unfreed memory blocks' "$heap"; then
  echo "heaptrc reported a leak:" >&2
  cat "$heap" >&2
  exit 1
fi
rm -f "$heap"
echo "heaptrc: no leaks"
exit "$status"
