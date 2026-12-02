#!/usr/bin/env python3
"""Count list scheduler work and retain native O3 disassembly. Timing is opt-in."""
import argparse
import hashlib
import json
import os
from pathlib import Path
import statistics
import subprocess
import tarfile

ROOT = Path(__file__).resolve().parents[2]
ORIGINAL = ROOT / "experiments/destination-higher-order"
RUNTIME = ROOT / "src/runtime"
REFERENCE = json.loads((ORIGINAL / "counts.json").read_text())
CASES = {"sparse": (32, 4064), "dense": (1024, 0),
         "active32": (32, 0), "dormant4064": (0, 4064)}
STATS = """scan_visits candidate_visits wait_edge_visits wait_head_visits
    dependent_edge_visits enqueue_attempts enqueues fallbacks delta_attempts
    delta_refreshes delta_nodes delta_stable_hits stable_tail_checks stable_tail_skips
    stable_tail_nodes edge_links edge_unlinks block_visits block_activations block_moves
    block_splits block_merges block_redistributions order_steps tree_steps""".split()
HOOK = r'''
static rz_channel_t probe_channel;
static struct visit_counts {
    uint64_t visits, signal_page_changes, tail_page_changes, wait_page_changes;
    uint64_t signal_tail_same_page, tail_wait_same_page;
    uintptr_t signal_page, tail_page, wait_page;
    uint32_t epoch;
} probe_visits[2];

static void probe_visit(void)
{
    rz_signal_t *s = rz_heap_cursor;
    rz_object_t *tail = rz_unbox_ptr(s->tail);
    assert(rz_object_tag(tail) == RZ_TAG_LATER_APP);
    rz_object_t *wait = rz_unbox_ptr(rz_object_get_field(tail, 1));
    assert(rz_object_tag(wait) == RZ_TAG_LATER_WAIT);
    bool active = rz_object_get_field(wait, 0).as.i64 == probe_channel;
    struct visit_counts *p = &probe_visits[active];
    // 4 KiB virtual-address bins, not hardware page/TLB or cache events.
    uintptr_t sp = (uintptr_t)s >> 12, tp = (uintptr_t)tail >> 12;
    uintptr_t wp = (uintptr_t)wait >> 12;
    if (p->epoch == rz_heap_epoch) {
        p->signal_page_changes += p->signal_page != sp;
        p->tail_page_changes += p->tail_page != tp;
        p->wait_page_changes += p->wait_page != wp;
    }
    p->epoch = rz_heap_epoch;
    p->signal_page = sp;
    p->tail_page = tp;
    p->wait_page = wp;
    p->visits++;
    p->signal_tail_same_page += sp == tp;
    p->tail_wait_same_page += tp == wp;
}
'''
VISIT_FIELDS = ("visits", "signal_page_changes", "tail_page_changes", "wait_page_changes",
                "signal_tail_same_page", "tail_wait_same_page")


def sha(p):
    return hashlib.sha256(p.read_bytes()).hexdigest()


def run(cmd, commands):
    cmd = list(map(str, cmd))
    commands.append(cmd)
    return subprocess.check_output(cmd, cwd=ROOT, text=True)


def replace_once(text, old, new):
    assert text.count(old) == 1, old
    return text.replace(old, new)


def count_host(source):
    source = replace_once(source, "#define main generated_main",
                          "static void probe_visit(void);\n#define RZ_HEAP_VISIT() probe_visit()\n"
                          "#define main generated_main")
    source = replace_once(source, "#undef main", "#undef main\n" + HOOK)
    source = replace_once(source, "size_t expected_heap =", "probe_channel = chan;\n    size_t expected_heap =")
    stats = '\n'.join(f'    printf(",\\"{k}\\":%" PRIu64, rz_heap_stats.{k});' for k in STATS)
    visits = '\n'.join(f'    printf(",\\"%s_{k}\\":%" PRIu64, prefix, p->{k});' for k in VISIT_FIELDS)
    source = replace_once(source, '    printf("}");\n}', stats + '''
    for (unsigned i = 0; i < 2; ++i) {
        const char *prefix = i ? "active" : "dormant";
        struct visit_counts *p = &probe_visits[i];
''' + visits + '\n    }\n    printf("}");\n}')
    return source


def compare(a, b):
    assert a["digest"] == b["digest"]
    assert a["event_digests"] == b["event_digests"]
    for phase in ("setup", "events", "teardown"):
        assert a[phase]["heap_signals"] == b[phase]["heap_signals"]


def main():
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument("--evidence", type=Path, required=True, help="new output directory")
    p.add_argument("--cc", default="cc")
    p.add_argument("--timing", action="store_true", help="requires coordinated quiet window")
    p.add_argument("--counts", type=Path, help="results.json from count run")
    p.add_argument("--cpu", type=int)
    p.add_argument("--repetitions", type=int, default=12)
    args = p.parse_args()
    if args.timing and (args.counts is None or args.cpu not in os.sched_getaffinity(0)
                        or args.repetitions < 2 or args.repetitions % 2):
        p.error("--timing requires --counts, allowed --cpu and even --repetitions >=2")
    out = args.evidence.resolve()
    out.mkdir(parents=True, exist_ok=False)
    commands = []
    # Reuse exact recorded generated C. A later change only tightened its preprocessor guard.
    with tarfile.open(ORIGINAL / "timing-generated-evidence.tar.gz") as tar:
        (out / "model.c").write_bytes(tar.extractfile("model.c").read())
    assert sha(out / "model.c") == REFERENCE["metadata"]["generated_sha256"]["model.c"]
    for name, expected in REFERENCE["metadata"]["source_hashes"].items():
        if name.startswith("src/runtime/") or name == "experiments/destination-higher-order/host.c":
            assert sha(ROOT / name) == expected, name
    base = (ORIGINAL / "host.c").read_text()
    base = replace_once(base, "assert(active && events);", "assert((active || idle) && events);")
    (out / "host.c").write_text(base)
    (out / "host-count.c").write_text(count_host(base))
    metadata = {"cc": run([args.cc, "--version"], commands).splitlines()[0],
                "model_sha256": sha(out / "model.c"), "host_sha256": sha(out / "host.c"),
                "probe_sha256": sha(Path(__file__)), "timing": args.timing}
    results = {}
    if args.timing:
        ref = json.loads(args.counts.read_text())
        assert not ref["metadata"]["timing"]
        for key in ("cc", "model_sha256", "host_sha256", "probe_sha256"):
            assert ref["metadata"][key] == metadata[key], key
    try:
        for s in (0, 4):
            bins = {}
            for mode in ("direct", "ho"):
                stem = f"s{s}-{mode}"
                flags = [args.cc, "-I" + str(RUNTIME), "-I" + str(out),
                         f"-DRZ_HEAP_SCHEDULER={s}", "-DRZ_HEAP_DESTINATION=1",
                         f"-DRZ_HEAP_DESTINATION_HO={int(mode == 'ho')}"]
                # Preserve native paths separately from instrumentation. Do not execute
                # the O3 binary unless the explicit timing option is supplied.
                native = out / (stem + "-native")
                run([*flags, "-O3", out / "host.c", "-o", native, "-lm"], commands)
                (out / (stem + ".asm")).write_text(run(["objdump", "-d", native], commands))
                (out / (stem + ".symbols")).write_text(run(["nm", "-S", "--size-sort", native], commands))
                if args.timing:
                    bins[mode] = native
                else:
                    counted = out / (stem + "-counts")
                    run([*flags, "-O3", "-DRZ_HEAP_STATS", "-DDH_COUNT",
                         out / "host-count.c", "-o", counted, "-lm"], commands)
                    bins[mode] = counted
            for density, (active, idle) in CASES.items():
                key = f"s{s}-list-{density}"
                argv = ["list", active, idle, 64]
                if args.timing:
                    samples = {"direct": [], "ho": []}
                    for i in range(args.repetitions):
                        order = ("direct", "ho") if i % 2 == 0 else ("ho", "direct")
                        for mode in order:
                            row = json.loads(run(["taskset", "-c", args.cpu, bins[mode], *argv], commands))
                            compare(row, ref["results"][key][mode])
                            assert row["step_ns"] > 0
                            samples[mode].append(row["step_ns"])
                    ratios = [h/d for h, d in zip(samples["ho"], samples["direct"])]
                    results[key] = {"samples_ns": samples, "ratios": ratios,
                                    "median_paired_ratio": statistics.median(ratios)}
                    continue
                rows = {}
                for mode, binary in bins.items():
                    row = json.loads(run([binary, *argv], commands))
                    assert row["step_ns"] == 0
                    assert row["teardown"]["heap_signals"] == row["teardown"]["live_edges"] == 0
                    delta = {k: val - row["setup"][k] for k, val in row["events"].items()}
                    row["delta"] = delta
                    assert delta["active_visits"] == delta["attempts"] == active * 64
                    assert delta["dormant_visits"] == (idle * 64 if s == 0 else 0)
                    assert delta["scan_visits"] + delta["candidate_visits"] == delta["active_visits"] + delta["dormant_visits"]
                    assert delta["fallbacks"] == 0
                    assert delta["hits"] == (active * 64 if mode == "ho" else 0)
                    assert delta["signal_allocations"] == (active * 64 if mode == "direct" else 0)
                    if density in ("sparse", "dense"):
                        old = REFERENCE["results"][key][mode]
                        compare(row, old)
                        assert all(delta[k] == val for k, val in old["event_delta"].items())
                    rows[mode] = row
                compare(rows["direct"], rows["ho"])
                if s == 4:
                    compare(rows["direct"], results[f"s0-list-{density}"]["direct"])
                results[key] = rows
        if not args.timing:
            for s in (0, 4):
                for m in ("direct", "ho"):
                    sparse = results[f"s{s}-list-sparse"][m]["delta"]
                    active = results[f"s{s}-list-active32"][m]["delta"]
                    for k in ("attempts", "hits", "signal_allocations"):
                        assert sparse[k] == active[k], k
                    # Ready-blocks can allocate an additional block at a different
                    # occupancy. Scan has identical request counts and bytes.
                    if s == 0:
                        for k in ("allocation_requests", "requested_bytes"):
                            assert sparse[k] == active[k], k
        (out / "results.json").write_text(json.dumps({"metadata": metadata, "results": results}, indent=2) + "\n")
    finally:
        (out / "commands.json").write_text(json.dumps(commands, indent=2) + "\n")
    print(out / "results.json")


if __name__ == "__main__":
    main()
