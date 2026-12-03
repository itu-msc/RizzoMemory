#!/usr/bin/env bash
# Differential regression only. No runtime product edits or elapsed measurements.
set -euo pipefail
here=$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)
repo=$(git -C "$here" rev-parse --show-toplevel)
cd "$repo"
base=89195917385e35cfecf68fab9669f60cf3674eb8
patch_file="${FRONTIER_PATCH:-$here/../prototype/frontier.patch}"
out=$(mktemp -d "${TMPDIR:-/tmp}/rizzo-frontier-regression.XXXXXX")
echo "$out" > "$here/scratch-path.txt"
echo "Scratch: $out"
exec > >(tee "$here/run.log") 2>&1
set -x
git rev-parse HEAD
sha256sum "$patch_file"
mkdir -p "$out/baseline" "$out/prototype" "$out/generated"
git archive "$base" src/runtime | tar xf - -C "$out/baseline"
cp -a "$out/baseline/src" "$out/prototype/"
patch -d "$out/prototype" -p1 < "$patch_file"

# The compiler can be overridden to use a different pinned build.
compiler="${RIZZO_COMPILER:-$repo/_build/default/src/bin/main.exe}"
if [[ ! -x "$compiler" ]]; then opam exec -- dune build src/bin/main.exe; fi
sha256sum "$compiler"
export RIZZO_REUSE_MODE=hybrid RIZZO_PERCEUS=off RIZZO_LIST_PERFORMANCE=both RIZZO_TYPED_BACKEND=off
"$compiler" --overwrite-stdpath "$repo/src/stdlib" src/test/scheduler_model.rizz -o "$out/generated/scheduler_model"
"$compiler" --overwrite-stdpath "$repo/src/stdlib" experiments/destination-passing/destination-test.rizz -o "$out/generated/destination-test-generated"
sha256sum "$out/generated/"*.c

export ASAN_OPTIONS=halt_on_error=1:detect_leaks=1 UBSAN_OPTIONS=halt_on_error=1
native_flags=(-g -O1 -fno-omit-frame-pointer -fsanitize=address,undefined -fno-sanitize-recover=all -fno-pie -no-pie)
common_flags=(-DRZ_HEAP_STATS=1 -I"$out/generated" -include "$repo/experiments/ho-auto-policy/ho-auto.h")
probes=(interval block scheduler destination)
steps="${CHURN_STEPS:-20000}"
seeds=(1 2654435769 3735928559)
printf '\033[2;589008H\033[7;977905H\033[7;316867H\033[8;306759H\033[8;125761H' > "$out/expected-effect"
sources=("$here/interval-probe.c" "$repo/experiments/ready-blocks/block-probe.c"
         "$repo/src/test/scheduler_native.c" "$repo/experiments/destination-passing/destination-test.c")
modes=(scan ready shortcut interval ready-lean shortcut-lean interval-lean ready-heads shortcut-heads interval-heads)
emcc="${EMCC:-$(command -v emcc || true)}"
if [[ -z "$emcc" && -x /tmp/rizzo-web.hFZAnf/emsdk-4.0.10/upstream/emscripten/emcc ]]; then
    emcc=/tmp/rizzo-web.hFZAnf/emsdk-4.0.10/upstream/emscripten/emcc
fi
if [[ -z "$emcc" ]]; then echo "SKIP Node Wasm: emcc not found."; else "$emcc" --version; fi
for mode in "${modes[@]}"; do
    flags=(-DRZ_HEAP_SCHEDULER=4)
    runtime="$out/baseline/src/runtime"
    case "$mode" in
        scan) flags=(-DRZ_HEAP_SCHEDULER=0);;
        shortcut*) runtime="$out/prototype/src/runtime"; flags+=(-DRZ_HEAP_FRONT_ORDER=1);;
        interval*) runtime="$out/prototype/src/runtime"; flags+=(-DRZ_HEAP_FRONT_ORDER=1 -DRZ_HEAP_INTERVAL_ACTIVATION=1);;
    esac
    case "$mode" in
        *-lean) flags+=(-DRZ_HEAP_DEFER_BLOCKS=1 -DRZ_HEAP_STABLE_TAIL=2 -DRZ_HEAP_DESTINATION=1);;
        *-heads) flags+=(-DRZ_HEAP_CHANNEL_HEADS=1 -DRZ_HEAP_DEFER_BLOCKS=1 -DRZ_HEAP_STABLE_TAIL=2 -DRZ_HEAP_DESTINATION=1);;
    esac
    for i in "${!probes[@]}"; do
        probe="${probes[i]}"
        src="${sources[i]}"
        name="$out/$mode-$probe"
        "${CC:-cc}" "${native_flags[@]}" "${common_flags[@]}" "${flags[@]}" -I"$runtime" "$src" -o "$name" -lm
        "$name" > "$name.trace" 2> "$name.stderr"
        cmp "$out/scan-$probe.trace" "$name.trace"
        if [[ $probe == destination ]]; then cmp "$out/expected-effect" "$name.trace"; fi
        if [[ $probe == scheduler ]]; then
            "$name" --configuration
            for seed in "${seeds[@]}"; do
                "$name" "$seed" "$steps" > "$name-$seed.trace" 2> "$name-$seed.stderr"
                cmp "$out/scan-$probe-$seed.trace" "$name-$seed.trace"
            done
            status=0
            "$name" --nested > "$name-nested.trace" 2> "$name-nested.stderr" || status=$?
            [[ $status == 1 && ! -s "$name-nested.trace" ]]
            grep -Fx 'Runtime error: nested heap update' "$name-nested.stderr"
        fi
        # Node Wasm controls in the same four core and three lean modes.
        if [[ -n "$emcc" && $mode != *-heads ]]; then
            "$emcc" -O1 -g -sENVIRONMENT=node -sALLOW_MEMORY_GROWTH=1 -sABORTING_MALLOC=0 -sNODERAWFS=1 \
                "${common_flags[@]}" "${flags[@]}" -I"$runtime" "$src" -o "$name.js" -lm
            node "$name.js" > "$name.wasm.trace" 2> "$name.wasm.stderr"
            cmp "$out/scan-$probe.trace" "$name.wasm.trace"
            if [[ $probe == scheduler ]]; then
                for seed in "${seeds[@]}"; do
                    node "$name.js" "$seed" "$steps" > "$name-$seed.wasm.trace" 2> "$name-$seed.wasm.stderr"
                    cmp "$out/scan-$probe-$seed.trace" "$name-$seed.wasm.trace"
                done
            fi
        fi
        echo "PASS $mode $probe"
    done
done
# Preserve compact evidence rather than binaries and repetitive traces.
(cd "$out"; sha256sum -- *.trace) > "$here/traces.sha256"
cp "$out"/interval*-interval.stderr "$here/" # Directed interval counters for each prototype configuration.
echo "PASS all requested regression modes"
