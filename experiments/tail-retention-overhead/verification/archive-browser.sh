#!/usr/bin/env bash
# Archive the exact registered browser files, pin manifests, and correctness reports.
# Excludes dependencies and any future timing results.
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
s=$(realpath "${1:?Scratch root}")
b="$s/browser"
out=$(realpath -m "${2:?Fresh archive directory}")
mkdir "$out"
cd "$b"
{
  printf '%s\n' modes.txt timing-modes.txt reference-check.log runners.sha256 toolchain.txt lean-ready.sha256 node-verification.json
  for m in $(cat modes.txt); do
    find "$m" -type f ! -path '*/node_modules/*' ! -name '*browser-*.json' -print
    for f in "$m".*; do
      case "$f" in
        *.sha256|*.log|*.imported-path.txt|*.browser-verification.json|*.browser-verification.stderr) printf '%s\n' "$f";;
      esac
    done
  done
  find lean-ready -type f ! -path '*/node_modules/*' -print
} | LC_ALL=C sort -u > "$out/browser-members.txt"
while IFS= read -r file; do sha256sum "$file"; done < "$out/browser-members.txt" > "$out/browser-evidence.sha256"
tar -czf "$out/browser-evidence.tar.gz" -T "$out/browser-members.txt"
temp=$(mktemp -d)
trap 'rm -rf "$temp"' EXIT
tar -xzf "$out/browser-evidence.tar.gz" -C "$temp"
(cd "$temp" && sha256sum -c "$out/browser-evidence.sha256") > "$out/browser-archive-check.log"
