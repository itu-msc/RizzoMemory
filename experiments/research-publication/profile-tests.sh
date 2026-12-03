#!/usr/bin/env bash
# Verify the local profile's compiler environment and C argument forwarding.
# No Rizzo build, installed Emscripten, or generated files are needed.
set -euo pipefail
here=$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")" && pwd)
candidate=$(cd -- "$here/../research-candidate" && pwd)
profile="$candidate/profile-run.sh"
tmp=$(mktemp -d)
trap 'rm -rf -- "$tmp"' EXIT

cat > "$tmp/gcc" <<'MOCK'
#!/usr/bin/env bash
set -euo pipefail
printf '%s\n' "${0##*/}" \
    "$RIZZO_REUSE_MODE" "$RIZZO_PERCEUS" "$RIZZO_LIST_PERFORMANCE" \
    "$RIZZO_TYPED_BACKEND" "$RIZZO_SCALAR_CONTINUATIONS" "$@"
MOCK
cp "$tmp/gcc" "$tmp/custom-emcc"
cp "$tmp/gcc" "$tmp/frontend"
chmod +x "$tmp/"{gcc,custom-emcc,frontend}
clean=(env -i "PATH=$tmp:/usr/bin:/bin" "EMCC=$tmp/custom-emcc")
header="$candidate/../ho-auto-policy/ho-auto.h"
output_args=("input file.c" -o "$tmp/output file")
overrides=()
compiler_env=(hybrid off both off off)
count=0

check_compilers() {
    local mode=$1 compiler
    shift
    for compiler in gcc custom-emcc; do
        printf '%s\n' "$compiler" "${compiler_env[@]}" -include "$header" \
            "${expected_flags[@]}" "$@" > "$tmp/expected"
        if [[ $compiler == gcc ]]; then
            "${clean[@]}" "${overrides[@]}" "$profile" "$mode" gcc "$@" > "$tmp/actual"
        else
            "${clean[@]}" "${overrides[@]}" "$profile" "$mode" \
                bash -c 'exec "$EMCC" "$@"' profile-emcc "$@" > "$tmp/actual"
        fi
        diff -u "$tmp/expected" "$tmp/actual"
        count=$((count + 1))
    done
}

# Old profiles keep their scheduler settings and explicitly default all
# three new switches off. Dense is ready plus the three enabled switches.
for mode in ready delta scan dense; do
    case "$mode" in
        ready) scheduler=4; defer=1; stable=2 ;;
        delta) scheduler=3; defer=0; stable=2 ;;
        scan)  scheduler=0; defer=0; stable=0 ;;
        dense) scheduler=4; defer=1; stable=2 ;;
    esac
    if [[ $mode == dense ]]; then
        compiler_env=(hybrid off both off int)
        fusion=1
        tail=1
    else
        compiler_env=(hybrid off both off off)
        fusion=0
        tail=0
    fi
    expected_flags=(-DRZ_HEAP_SCHEDULER="$scheduler" -DRZ_HEAP_DESTINATION=1
        -DRZ_HEAP_DEFER_BLOCKS="$defer" -DRZ_HEAP_STABLE_TAIL="$stable"
        -DRZ_HEAP_CHANNEL_HEADS=0 -DRZ_HEAP_DELAY_FUSION="$fusion"
        -DRZ_HEAP_TAIL_REPLACEMENT="$tail")
    check_compilers "$mode" "${output_args[@]}"
done

# Environment overrides work on dense (including off) and old modes
# (including explicit opt-in). HO remains automatic unless overridden.
overrides=(RIZZO_REUSE_MODE=eager RIZZO_PERCEUS=both-stores
    RIZZO_LIST_PERFORMANCE=off RIZZO_TYPED_BACKEND=int
    RIZZO_SCALAR_CONTINUATIONS=off RZ_HEAP_SCHEDULER=3
    RZ_HEAP_DESTINATION=0 RZ_HEAP_DESTINATION_HO=1
    RZ_HEAP_DEFER_BLOCKS=1 RZ_HEAP_STABLE_TAIL=0 RZ_HEAP_CHANNEL_HEADS=1
    RZ_HEAP_DELAY_FUSION=0 RZ_HEAP_TAIL_REPLACEMENT=0)
compiler_env=(eager both-stores off int off)
expected_flags=(-DRZ_HEAP_SCHEDULER=3 -DRZ_HEAP_DESTINATION=0
    -DRZ_HEAP_DEFER_BLOCKS=1 -DRZ_HEAP_STABLE_TAIL=0 -DRZ_HEAP_CHANNEL_HEADS=1
    -DRZ_HEAP_DESTINATION_HO=1 -DRZ_HEAP_DELAY_FUSION=0 -DRZ_HEAP_TAIL_REPLACEMENT=0)
check_compilers dense "${output_args[@]}"

overrides=(RIZZO_SCALAR_CONTINUATIONS=int
    RZ_HEAP_DELAY_FUSION=1 RZ_HEAP_TAIL_REPLACEMENT=1 RZ_HEAP_SCHEDULER=4)
compiler_env=(hybrid off both off int)
expected_flags=(-DRZ_HEAP_SCHEDULER=4 -DRZ_HEAP_DESTINATION=1
    -DRZ_HEAP_DEFER_BLOCKS=1 -DRZ_HEAP_STABLE_TAIL=2 -DRZ_HEAP_CHANNEL_HEADS=0
    -DRZ_HEAP_DELAY_FUSION=1 -DRZ_HEAP_TAIL_REPLACEMENT=1)
check_compilers scan "${output_args[@]}"

# Explicit C arguments suppress injected definitions, even when they
# conflict with the environment. Cover joined and separate -D and -U.
overrides=(RZ_HEAP_DESTINATION_HO=1 RZ_HEAP_DELAY_FUSION=1 RZ_HEAP_TAIL_REPLACEMENT=1)
expected_flags=(-DRZ_HEAP_DEFER_BLOCKS=1 -DRZ_HEAP_STABLE_TAIL=2 -DRZ_HEAP_CHANNEL_HEADS=0)
check_compilers dense -DRZ_HEAP_SCHEDULER=0 -D RZ_HEAP_DESTINATION=0 \
    -URZ_HEAP_DESTINATION_HO -D RZ_HEAP_DELAY_FUSION=0 \
    -URZ_HEAP_TAIL_REPLACEMENT "${output_args[@]}"
expected_flags=(-DRZ_HEAP_SCHEDULER=4 -DRZ_HEAP_DESTINATION=1
    -DRZ_HEAP_DEFER_BLOCKS=1 -DRZ_HEAP_STABLE_TAIL=2 -DRZ_HEAP_CHANNEL_HEADS=0
    -DRZ_HEAP_DESTINATION_HO=1)
check_compilers dense -U RZ_HEAP_DELAY_FUSION -DRZ_HEAP_TAIL_REPLACEMENT=0 "${output_args[@]}"
check_compilers dense -DRZ_HEAP_DELAY_FUSION=0 -U RZ_HEAP_TAIL_REPLACEMENT "${output_args[@]}"
check_compilers dense -DRZ_HEAP_DELAY_FUSION -D RZ_HEAP_TAIL_REPLACEMENT "${output_args[@]}"

# The frontend receives its arguments intact; explicit options are resolved
# by the real Rizzo compiler, not by the profile wrapper.
frontend_args=(--scalar-continuations off "input file.rizz" -o "$tmp/explicit output")
printf '%s\n' frontend hybrid off both off int "${frontend_args[@]}" > "$tmp/expected"
"${clean[@]}" "$profile" dense frontend "${frontend_args[@]}" > "$tmp/actual"
diff -u "$tmp/expected" "$tmp/actual"
count=$((count + 1))

check_invalid() {
    local message=$1 status=0
    shift
    "${clean[@]}" "$@" > "$tmp/actual" 2> "$tmp/error" || status=$?
    [[ $status == 2 && ! -s "$tmp/actual" ]]
    grep -Fq "$message" "$tmp/error"
    count=$((count + 1))
}
check_invalid 'Unknown local profile: off' "$profile" off gcc
check_invalid 'Unknown local profile: unknown' "$profile" unknown gcc
check_invalid 'ready|delta|scan|dense COMMAND' "$profile"
check_invalid 'Invalid RZ_HEAP_SCHEDULER' RZ_HEAP_SCHEDULER=5 "$profile" dense gcc
printf 'Passed %s local profile checks.\n' "$count"
