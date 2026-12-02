#!/usr/bin/env python3
"""Prepare actual compiler-generated Node Wasm list benchmarks, then time serial AB/BA pairs.

Use the same emcc and Node PATH for both commands. Preparation verifies results
with the existing independent native oracle, without taking timing samples.

    python3 experiments/list-performance/wasm-timing.py prepare --directory /tmp/list-wasm
    python3 experiments/list-performance/wasm-timing.py time --directory /tmp/list-wasm --cpu 2
"""
import argparse
import hashlib
import itertools
import json
import os
from pathlib import Path
import statistics
import subprocess
import tarfile

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[1]
MODES = ("off", "transfer", "callback", "both")
CASES = tuple(itertools.product(("append", "reverse", "map-int", "map"), ("unique", "shared")))
EXPECTED_COMPILER = "b7afc092dead0b885daba85f00d8b89ba4a4e10b0b41897ab03d64cacd7b1798"


def sha(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()


def run(*argv, env=None):
    return subprocess.check_output([str(x) for x in argv], cwd=ROOT, env=env, text=True)


def dump(path, data):
    path.write_text(json.dumps(data, indent=2) + "\n")


def read(path):
    return json.loads(path.read_text())


def case_key(case):
    return "/".join(case)


def prepare(args):
    compiler = args.compiler.resolve()
    if sha(compiler) != EXPECTED_COMPILER:
        raise ValueError("Expected the pinned compiler executable; do not rebuild it.")
    directory = args.directory
    directory.mkdir(parents=True)
    env = {k: v for k, v in os.environ.items() if not k.startswith("RIZZO_") and k != "EMCC_CFLAGS"}
    source = directory / "source.rizz"
    with tarfile.open(HERE / "baseline/linked-code.tar.gz") as archive:
        source.write_bytes(archive.extractfile("perceus-model.rizz").read())
    driver = ROOT / "experiments/perceus/driver.c"
    timing_driver = ROOT / "experiments/perceus/timing_driver.c"
    # Preserve the independent oracle. Remove only its native profiler calls
    # from the single-transform, untimed verification executable.
    oracle, main = driver.read_text().split("int main(", 1)
    (directory / "pure_oracles.h").write_text(oracle)
    main = main.replace("    pc_clear();\n", "")
    main = main.replace('    printf("{\\"profile\\":"); dp_print();\n', "")
    main = main.replace('printf(",\\"digest\\":', 'printf("{\\"digest\\":')
    verification_driver = directory / "verify.c"
    verification_driver.write_text(oracle + "int main(" + main)
    flags = ["-std=c11", "-DRZ_HEAP_SCHEDULER=4",
             "-DRZ_HEAP_DESTINATION=0", "-DRZ_HEAP_DESTINATION_HO=0",
             "-DRZ_HEAP_DEFER_BLOCKS=0", "-DRZ_HEAP_STABLE_TAIL=0",
             "-DRZ_HEAP_CHANNEL_HEADS=0", "-sENVIRONMENT=node", "-sEXIT_RUNTIME=1",
             "-sSTACK_SIZE=1048576", "-sALLOW_MEMORY_GROWTH=1"]
    manifest = {
        "compiler_sha256": sha(compiler), "script_sha256": sha(Path(__file__)),
        "source_sha256": sha(source), "oracle_sha256": sha(driver),
        "timing_driver_sha256": sha(timing_driver),
        "runtime_hashes": {p.name: sha(p) for p in sorted((ROOT / "src/runtime").glob("*.h"))},
        "stdlib_hashes": {str(p.relative_to(ROOT)): sha(p) for p in sorted((ROOT / "src/stdlib").rglob("*")) if p.is_file()},
        "emcc": run("emcc", "--version", env=env), "node": run("node", "--version", env=env).strip(),
        "flags": flags, "variants": {}, "digests": {},
    }
    for perceus in args.perceus:
        for mode in MODES:
            key = f"{perceus}/{mode}"
            dest = directory / key
            dest.mkdir(parents=True)
            model = dest / "model.c"
            run(compiler, "--overwrite-stdpath", ROOT / "src/stdlib",
                "--reuse-mode", "eager", "--perceus", perceus, "--typed-backend", "off",
                "--list-performance", mode, "-o", dest / "model", source, env=env)
            common = ["emcc", *flags, f"-I{dest}", f"-I{ROOT / 'src/runtime'}", f"-I{directory}"]
            run(*common, "-O1", "-g", "-fsanitize=address", verification_driver, "-o", dest / "verify.js", env=env)
            run(*common, "-O3", timing_driver, "-o", dest / "timing.js", env=env)
            text = model.read_text()
            witnesses = {
                "transfer": text.count("rz_object_t *rz_fused_owner_"),
                "callback1": text.count("rz_apply1_retained("),
                "callback2": text.count("rz_apply2_retained("),
            }
            assert bool(witnesses["transfer"]) == (mode in ("transfer", "both")), (key, witnesses)
            assert bool(witnesses["callback1"] or witnesses["callback2"]) == (mode in ("callback", "both")), (key, witnesses)
            manifest["variants"][key] = {
                "witnesses": witnesses,
                "hashes": {p.name: sha(p) for p in [model, *sorted(dest.glob("*.js")), *sorted(dest.glob("*.wasm"))]},
            }
            for case in CASES:
                result = read_output(run("node", dest / "verify.js", *case, env={**env, "ASAN_OPTIONS": "detect_leaks=1"}))
                expected = manifest["digests"].setdefault(case_key(case), result["digest"])
                assert result["digest"] == expected, (key, case, result)
            print(key, "verified", witnesses, flush=True)
    assert sha(compiler) == manifest["compiler_sha256"]
    dump(directory / "manifest.json", manifest)


def read_output(output):
    return json.loads(output.strip())


def timing(args):
    directory = args.directory
    manifest = read(directory / "manifest.json")
    assert manifest["script_sha256"] == sha(Path(__file__))
    assert manifest["node"] == run("node", "--version").strip()
    for key, variant in manifest["variants"].items():
        for name, digest in variant["hashes"].items():
            assert sha(directory / key / name) == digest, (key, name)
    result = {
        "manifest_sha256": sha(directory / "manifest.json"), "cpu": args.cpu,
        "pairs": args.pairs, "iterations": args.iterations, "batch": args.batch,
        "results": {},
    }
    for perceus in sorted({key.split("/")[0] for key in manifest["variants"]}):
        for case in CASES:
            for mode in MODES[1:]:
                left, right = f"{perceus}/off", f"{perceus}/{mode}"
                samples = {left: [], right: []}
                for rep in range(args.pairs):
                    for key in ((left, right) if rep % 2 == 0 else (right, left)):
                        row = read_output(run("taskset", "-c", args.cpu, "node", directory / key / "timing.js",
                                              *case, args.iterations, args.batch))
                        assert row["digest"] == manifest["digests"][case_key(case)], (key, case)
                        assert row["iterations"] == args.iterations and row["transform_ns"] > 0
                        samples[key].append(row["transform_ns"])
                ratios = [r / l for l, r in zip(samples[left], samples[right])]
                name = f"{perceus}/{case_key(case)}/{mode}_vs_off"
                result["results"][name] = {"samples_ns": samples, "ratios": ratios,
                                             "median_ratio": statistics.median(ratios)}
                print(name, result["results"][name]["median_ratio"], flush=True)
    dump(args.output, result)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    sub = parser.add_subparsers(dest="command", required=True)
    p = sub.add_parser("prepare")
    p.add_argument("--directory", required=True, type=Path)
    p.add_argument("--compiler", type=Path, default=ROOT / "_build/default/src/bin/main.exe")
    p.add_argument("--perceus", choices=("off", "both-stores"), nargs="+", default=["off", "both-stores"])
    t = sub.add_parser("time")
    t.add_argument("--directory", required=True, type=Path)
    t.add_argument("--cpu", required=True, type=int)
    t.add_argument("--pairs", type=int, default=12)
    t.add_argument("--iterations", type=int, default=2048)
    t.add_argument("--batch", type=int, default=256)
    t.add_argument("--output", required=True, type=Path)
    args = parser.parse_args()
    args.directory = args.directory.resolve()
    if args.command == "prepare":
        prepare(args)
    else:
        if args.output.exists() or args.cpu not in os.sched_getaffinity(0) or args.pairs < 2 or args.pairs % 2 or min(args.iterations, args.batch) < 1:
            parser.error("Time requires a new output path, an allowed CPU, an even number of pairs >= 2 and positive iterations/batch.")
        timing(args)


if __name__ == "__main__":
    main()
