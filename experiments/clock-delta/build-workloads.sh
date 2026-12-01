#!/usr/bin/env bash
set -euo pipefail

if [[ $# == 0 ]]; then
    echo "Usage: $0 ARTIFACT_DIR [baseline|scan|delta|delta-eager|base|auto ...]" >&2
    exit 2
fi

artifact_dir=$1
shift
mkdir -p -- "$artifact_dir"
artifact_dir=$(cd -- "$artifact_dir" && pwd)
root=$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")/../.." && pwd)
scratch=$(mktemp -d "${TMPDIR:-/tmp}/rizzo-clock-delta-build.XXXXXX")
trap 'rm -rf -- "$scratch"' EXIT

baseline=37440a9738a6e74018bdb52b28418c2faf2806cc
original=06928db6f27c8e00bdf95d7b70fa00f65bca869c
eager=42096994cb8c24ccc48b4202ac1b2bc4668dca31

archive_tree() {
    local commit=$1 tree=$scratch/$1
    if [[ ! -d $tree ]]; then
        mkdir -p -- "$tree"
        git -C "$root" archive "$commit" | tar -xf - -C "$tree"
        # Share the workload and instrumentation. Keep the archived compiler,
        # Rizzo program, and runtime headers at their original revisions.
        cp -- "$root/web/build-spreadsheet.sh" "$root/web/spreadsheet-host.c" "$tree/web/"
    fi
}

if [[ $# == 0 ]]; then
    set -- baseline scan delta
fi
for variant in "$@"; do
    tree=$root
    extra_stats=0
    case $variant in
        base)
            archive_tree "$original"
            tree=$scratch/$original
            scheduler=
            ;;
        baseline|auto)
            archive_tree "$baseline"
            tree=$scratch/$baseline
            scheduler=auto
            if [[ $variant == baseline ]]; then
                scheduler=candidate
            fi
            ;;
        delta-eager)
            archive_tree "$eager"
            tree=$scratch/$eager
            scheduler=delta
            extra_stats=1
            ;;
        scan|delta)
            scheduler=$variant
            extra_stats=1
            ;;
        *)
            echo "Unknown workload build: $variant" >&2
            exit 2
            ;;
    esac

    generated=$artifact_dir/$variant
    dune_root=$scratch/dune/${tree##*/}
    mkdir -p -- "$dune_root"
    if [[ ! -e $dune_root/src ]]; then
        # rizzoc resolves the runtime and stdlib relative to its executable.
        ln -s -- "$tree/src" "$dune_root/src"
    fi
    (
        cd -- "$tree"
        env -u RIZZOC -u RZ_HEAP_SCHEDULER DUNE_BUILD_DIR="$dune_root/build" \
            RIZZO_SCHEDULER="$scheduler" SHEET_BUILD_DIR="$scratch/c-$variant" \
            SHEET_GENERATED_DIR="$generated" SHEET_CLOCK_DELTA_WORKLOAD=1 \
            SHEET_CLOCK_DELTA_STATS="$extra_stats" bash web/build-spreadsheet.sh
    )
    printf '%s %s\n' "$variant" "$generated"
done
