#!/usr/bin/env bash
# Local-only profile. No compiler or runtime defaults are changed.
set -euo pipefail
if (( $# < 2 )); then
    echo "Usage: $0 ready|delta|scan|dense COMMAND [ARGS...]" >&2
    exit 2
fi
scalar=off
fusion=0
tail=0
case "$1" in
    ready) scheduler=4 ;;
    delta) scheduler=3 ;;
    scan) scheduler=0 ;;
    dense) scheduler=4; scalar=int; fusion=1; tail=1 ;;
    *) echo "Unknown local profile: $1" >&2; exit 2 ;;
esac
shift
here=$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")" && pwd)
export RZ_CANDIDATE_HO_HEADER="$here/../ho-auto-policy/ho-auto.h"
export RZ_HEAP_SCHEDULER="${RZ_HEAP_SCHEDULER-$scheduler}"
case "$RZ_HEAP_SCHEDULER" in
    0|1|2) defer=0; stable=0 ;;
    3) defer=0; stable=2 ;;
    4) defer=1; stable=2 ;;
    *) echo "Invalid RZ_HEAP_SCHEDULER" >&2; exit 2 ;;
esac
export RZ_HEAP_DESTINATION="${RZ_HEAP_DESTINATION-1}"
export RZ_HEAP_DEFER_BLOCKS="${RZ_HEAP_DEFER_BLOCKS-$defer}"
export RZ_HEAP_STABLE_TAIL="${RZ_HEAP_STABLE_TAIL-$stable}"
export RZ_HEAP_CHANNEL_HEADS="${RZ_HEAP_CHANNEL_HEADS-0}"
export RIZZO_REUSE_MODE="${RIZZO_REUSE_MODE-hybrid}"
export RIZZO_PERCEUS="${RIZZO_PERCEUS-off}"
export RIZZO_LIST_PERFORMANCE="${RIZZO_LIST_PERFORMANCE-both}"
export RIZZO_TYPED_BACKEND="${RIZZO_TYPED_BACKEND-off}"
export RIZZO_SCALAR_CONTINUATIONS="${RIZZO_SCALAR_CONTINUATIONS-$scalar}"
export RZ_HEAP_DELAY_FUSION="${RZ_HEAP_DELAY_FUSION-$fusion}"
export RZ_HEAP_TAIL_REPLACEMENT="${RZ_HEAP_TAIL_REPLACEMENT-$tail}"
# HO is deliberately not given a value here. The force-included policy
# decides after the C command-line flags have been resolved.
export RZ_CANDIDATE_REAL_GCC=$(command -v gcc)
export RZ_CANDIDATE_REAL_EMCC=$(command -v "${EMCC:-emcc}" || true)
tmp=$(mktemp -d)
trap 'rm -rf -- "$tmp"' EXIT
ln -s "$here/profile-cc.sh" "$tmp/gcc"
export PATH="$tmp:$PATH"
if [[ -n $RZ_CANDIDATE_REAL_EMCC ]]; then
    ln -s "$here/profile-cc.sh" "$tmp/emcc"
    export EMCC="$tmp/emcc"
fi
"$@"
