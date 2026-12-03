#!/usr/bin/env bash
set -euo pipefail
flags=(-include "$HO_AUTO_HEADER" -DRZ_HEAP_SCHEDULER=4 -DRZ_HEAP_DESTINATION=1)
if [[ $HO_MODE != auto ]]; then flags+=("-DRZ_HEAP_DESTINATION_HO=$HO_MODE"); fi
printf '%q ' "$REAL_EMCC" "${flags[@]}" "$@" >> "$HO_LOG"
printf '\n' >> "$HO_LOG"
exec "$REAL_EMCC" "${flags[@]}" "$@"
