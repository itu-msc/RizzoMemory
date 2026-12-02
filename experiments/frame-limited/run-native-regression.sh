#!/usr/bin/env bash
# Linux native regression. ASan's malloc_usable_size reports the requested
# allocation size; the tests also use its quarantine to distinguish allocation
# identity from a fresh allocation at a recently freed address.
set -euo pipefail
repo=$(git rev-parse --show-toplevel)
cd "$repo"
here="$repo/experiments/frame-limited"
if [[ -f /tmp/rizzo-dense-ui-toolchain.wD5R3d/env.sh ]]; then
    source /tmp/rizzo-dense-ui-toolchain.wD5R3d/env.sh
fi
tmp=$(mktemp -d "${TMPDIR:-/tmp}/rizzo-frame-native.XXXXXX")
trap 'rm -rf -- "$tmp"' EXIT
export ASAN_OPTIONS="${ASAN_OPTIONS:+$ASAN_OPTIONS:}halt_on_error=1:detect_leaks=1:quarantine_size_mb=64"
export UBSAN_OPTIONS="${UBSAN_OPTIONS:+$UBSAN_OPTIONS:}halt_on_error=1"

# The original fixture emits var219 as the reset token for this local.
# Rename the local without changing the compiler's earlier name allocations.
# Keep the benchmark fixture itself unchanged.
sed -e 's/let p = make_pair a b in/let var219 = make_pair a b in/' \
    -e 's/(snd p, fst p)/(snd var219, fst var219)/' \
    "$here/fixtures.rizz" > "$tmp/collision.rizz"
if ! opam exec -- dune exec rizzoc -- --reuse-mode drop-guided \
    --overwrite-stdpath src/stdlib --print-ast:rc \
    -o "$tmp/collision" "$tmp/collision.rizz" > "$tmp/collision.rc" 2>&1; then
    cat "$tmp/collision.rc" >&2
    exit 1
fi
[[ -x "$tmp/collision" ]]

for reuse in eager drop-guided disabled; do
    mkdir "$tmp/$reuse"
    if ! opam exec -- dune exec rizzoc -- --reuse-mode "$reuse" \
        --overwrite-stdpath src/stdlib --print-ast:rc \
        -o "$tmp/$reuse/frame-generated" "$here/native-regression.rizz" > "$tmp/$reuse/rc" 2>&1; then
        cat "$tmp/$reuse/rc" >&2
        exit 1
    fi
done

python3 - "$tmp" <<'PY'
from pathlib import Path
import difflib
import re
import sys

root = Path(sys.argv[1])
modes = ("eager", "drop-guided", "disabled")
dumps = {
    mode: re.sub(r"\x1b\[[0-9;]*m", "", (root / mode / "rc").read_text())
        .split("Compilation successful!")[0]
    for mode in modes
}
guided, disabled = dumps["drop-guided"], dumps["disabled"]
# Erasing reset/reuse must restore the exact reference-counted program,
# including ownership annotations, PAP wrappers, and the original drop sites.
erased = re.sub(r"let \w+ = reset (\w+) in", r"dec \1;", guided)
erased = re.sub(r"reuse \w+ in ", "", erased)
if erased != disabled:
    print("".join(difflib.unified_diff(disabled.splitlines(True), erased.splitlines(True),
                                      fromfile="disabled", tofile="erased drop-guided")), file=sys.stderr)
    raise SystemExit("Drop-guided reset/reuse changed the underlying dup/drop program")

def fn(mode, name):
    return re.search(r"^fun " + name + r"\(.*?(?=\n\n|\Z)", dumps[mode], re.M | re.S)[0]

def counts(body):
    return tuple(len(re.findall(r"\b" + op + r" ", body)) for op in ("inc", "dec", "reset", "reuse"))

def sites(mode, name):
    return counts(fn(mode, name))[2:]

expected = {
    # Mode order: eager, drop-guided, disabled. The list signal can still
    # match an ordinary two-field allocation, but never resets the signal.
    "frame_map":         (1, 0, 0),
    "frame_stop":        (2, 1, 0),
    "frame_list_signal": (1, 1, 0),
    "list_append":       (1, 1, 0),
    "list_reverse_acc":  (1, 1, 0),
    "frame_to_signal":   (1, 1, 0),
    "frame_to_fields":   (1, 1, 0),
    "frame_swap":        (0, 1, 0),
    "frame_branch":      (0, 0, 0),
    "frame_wrong_size":  (0, 0, 0),
    "frame_unknown":     (0, 0, 0),
    "frame_conflicting_return": (0, 0, 0),
    "frame_transitive_return":  (0, 1, 0),
    "frame_borrowed_pap": (0, 0, 0),
    "frame_owned_pap":   (0, 0, 0),
    "frame_global_swap": (1, 0, 0),
}
print("RC counts (inc, dec, reset, reuse):")
for name, n in expected.items():
    for mode, count in zip(modes, n):
        assert sites(mode, name) == (count, count), (mode, name, sites(mode, name))
    print(name, *(counts(fn(mode, name)) for mode in modes))
assert "reset" not in disabled and "reuse" not in disabled
stop = fn("drop-guided", "frame_stop")
true_arm, false_arm = re.search(r"match \w+ with\n\s*\| #0 (.*?)\n\s*\| #1 (.*)", stop, re.S).groups()
assert re.search(r"reuse \w+ in Signal", true_arm)
assert "reset" not in false_arm and "reuse" not in false_arm
assert not re.search(r"reuse \w+ in Signal", fn("drop-guided", "frame_list_signal"))
assert re.search(r"reset p in", fn("drop-guided", "frame_swap"))
assert re.search(r"dec p;\s+match", fn("drop-guided", "frame_branch"))
assert re.search(r"dec s;", fn("drop-guided", "frame_conflicting_return"))
assert re.search(r"reset p in", fn("drop-guided", "frame_transitive_return"))

collision = re.sub(r"\x1b\[[0-9;]*m", "", (root / "collision.rc").read_text())
body = re.search(r"^fun type_known_outside_match\(.*?(?=\n\n|\Z)", collision, re.M | re.S)[0]
assert "let var219 = make_pair(a, b) in" in body
token = re.search(r"let (\w+) = reset var219 in", body)[1]
assert token != "var219" and re.search(r"reuse " + token + r" in Ctor0", body)
print("Generated C compiles with the colliding source name and a distinct reset token.")
print("Drop-guided erases exactly to Disabled RC, and expected sites match.")
PY

flags=(-g -O1 -fno-omit-frame-pointer -fsanitize=address,undefined
       -fno-sanitize-recover=all -fno-pie -no-pie -DRZ_HEAP_STATS)
source src/test/scheduler-mode-flags.sh
for reuse in eager drop-guided disabled; do
    enabled=1
    [[ "$reuse" != disabled ]] || enabled=0
    for mode in 0 0-dest 3 3-dest 4 4-dest 4-defer-single-dest 4-heads-defer-single-dest; do
        mode_defines "$mode"
        for layout in normal debug; do
            layout_flags=()
            [[ "$layout" != debug ]] || layout_flags+=(-D__RZ_DEBUG_INFO)
            name="$reuse-$mode-$layout"
            "${CC:-cc}" "${flags[@]}" "${defines[@]}" -DFRAME_REUSE="$enabled" "${layout_flags[@]}" -Isrc/runtime -I"$tmp/$reuse" \
                "$here/native-regression.c" -o "$tmp/$name" -lm
            actual=$("$tmp/$name" --configuration)
            [[ $actual == "$expected_config" ]]
            if ! "$tmp/$name" > "$tmp/$name.log"; then
                cat "$tmp/$name.log" >&2
                exit 1
            fi
            grep '^FRAME TRACE ' "$tmp/$name.log" > "$tmp/$name.trace"
            diff -u "$tmp/eager-0-normal.trace" "$tmp/$name.trace"
            echo "ASan/UBSan native checks passed: $name configuration $actual"
        done
    done
done
