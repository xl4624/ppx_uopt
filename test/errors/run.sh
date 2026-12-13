#!/bin/sh
# Expand each case with the deriver and print the diagnostic it raises.
pp=$(realpath "$1")
shift
for f in "$@"; do
  echo "=== $(basename "$f")"
  "$pp" -null -impl "$f" 2>&1 | sed 's|^File "[^"]*/|File "|'
done
