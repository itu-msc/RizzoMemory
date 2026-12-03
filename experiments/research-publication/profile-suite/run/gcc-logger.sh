#!/usr/bin/env bash
set -euo pipefail
printf -v cmd '%q ' "$PROFILE_SUITE_REAL_GCC" "$@"
printf '%s\n' "$cmd" >> "$PROFILE_SUITE_CC_LOG"
exec "$PROFILE_SUITE_REAL_GCC" "$@"
