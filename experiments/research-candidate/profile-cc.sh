#!/usr/bin/env bash
set -euo pipefail
case "${0##*/}" in
    gcc) compiler=$RZ_CANDIDATE_REAL_GCC ;;
    emcc) compiler=$RZ_CANDIDATE_REAL_EMCC ;;
    *) echo "Use through profile-run.sh" >&2; exit 2 ;;
esac
flags=(-include "$RZ_CANDIDATE_HO_HEADER")
# Avoid duplicate definitions from generated build commands. An explicit
# C argument wins; environment values remain selectable per switch.
for name in RZ_HEAP_SCHEDULER RZ_HEAP_DESTINATION RZ_HEAP_DEFER_BLOCKS RZ_HEAP_STABLE_TAIL RZ_HEAP_CHANNEL_HEADS RZ_HEAP_DESTINATION_HO RZ_HEAP_DELAY_FUSION RZ_HEAP_TAIL_REPLACEMENT; do
    [[ -v $name ]] || continue
    explicit=0
    previous=
    for arg in "$@"; do
        case "$arg" in
            "-D$name"|"-D$name="*|"-U$name") explicit=1 ;;
            "$name"|"$name="*) [[ $previous == -D || $previous == -U ]] && explicit=1 ;;
        esac
        previous=$arg
    done
    (( explicit )) || flags+=("-D$name=${!name}")
done
exec "$compiler" "${flags[@]}" "$@"
