#!/usr/bin/env python3
"""Exact differential, synthetic patterns, and deterministic operation counts."""
import argparse
from collections import Counter
from itertools import product, permutations
import json
import random
from pathlib import Path
from frontier import Frontier, TAIL, WATCH


class Differential:
    """Independent list scan and ready set; model never supplies oracle order."""
    def __init__(self, signals=(), cap=32, validate=True, modes=Frontier.MODES):
        self.order = []
        self.ready = set()
        self.f = {m: Frontier(m, cap) for m in modes}
        self.validate = validate
        self.operations = Counter()
        for s in signals:
            self.insert(len(self.order), s)

    def check(self):
        if self.validate:
            for m, f in self.f.items():
                f.validate()
                assert self.ready == f.ready_signals(), (m, self.ready, f.ready_signals())
                assert self.order == [s for b in f.live_blocks() for s in b.slots]

    def insert(self, pos, sig):
        self.operations["insert"] += 1
        prev = self.order[pos - 1] if pos else None
        nxt = self.order[pos] if pos < len(self.order) else None
        for f in self.f.values():
            f.insert(sig, prev, nxt)
        self.order.insert(pos, sig)
        self.check()

    def deferred(self, source, sigs, edges, some):
        # Advance links new survivors before current, but registers them only
        # after notification. Deferred owners have no installed edges.
        self.operations["deferred_survivors"] += len(sigs)
        pos = self.order.index(source)
        self.notify(source, edges, some, first_live=not sigs and pos == 0)
        # Product registers right-to-left, using the indexed current successor.
        for sig in reversed(sigs):
            self.insert(pos, sig)

    def remove(self, sig):
        self.operations["remove"] += 1
        for f in self.f.values():
            f.remove(sig)
        self.order.remove(sig)
        self.ready.discard(sig)
        self.check()

    def enqueue(self, sig):
        self.operations["immediate_enqueue"] += 1
        self.ready.add(sig)
        for f in self.f.values():
            f.enqueue(sig)
        self.check()

    def seed(self, owners):
        self.operations["seed"] += 1
        self.ready.update(owners)
        for f in self.f.values():
            f.seed(owners)
        self.check()

    def notify(self, source, edges, some, first_live=None):
        self.operations["notify"] += 1
        if first_live is None:
            first_live = self.order[0] == source
        # Independent oracle scans all later live owners, ORs matching edge
        # masks and ignores traversal order, duplicates, self and earlier.
        masks = {}
        for owner, mask in edges:
            masks[owner] = masks.get(owner, 0) | mask
        for s in self.order[self.order.index(source)+1:]:
            if masks.get(s, 0) & (TAIL | (WATCH if some else 0)):
                self.ready.add(s)
        for f in self.f.values():
            f.notify(source, edges, some, first_live)
        self.check()

    def pop(self):
        self.operations["pop"] += 1
        expected = next((s for s in self.order if s in self.ready), None)
        if expected is not None:
            self.ready.remove(expected)
        for m, f in self.f.items():
            assert f.pop() == expected, (m, expected)
        self.check()
        return expected

    def drain(self):
        while self.pop() is not None:
            pass

    def clear(self):
        self.operations["fallback_clear"] += 1
        self.ready.clear()
        for f in self.f.values():
            f.clear()
        self.check()

    def reset_counts(self):
        for f in self.f.values():
            f.reset_counts()

    def counts(self):
        return {m: dict(sorted(f.c.items())) for m, f in self.f.items()}


def exhaustive():
    cases = 0
    # All masks, all possible ready subsets, all source positions, two watch
    # heads; reverse and natural dependency order with duplicates.
    for n in range(1, 5):
        for source, ready, masks, some, reverse in product(
                range(n), range(1 << n), product(range(4), repeat=n), (False, True), (False, True)):
            d = Differential(range(n), cap=4)
            d.seed([s for s in range(n) if ready >> s & 1])
            edges = [(s, masks[s]) for s in range(n) if masks[s]]
            if reverse:
                edges.reverse()
            d.notify(source, edges + edges[:1], some)
            d.drain()
            cases += 1
    # All permutations of edge order across multiple blocks, including an
    # earlier owner and self. Capacity 4 forces 3+ blocks in 8 signals.
    for source, order, some in product((0, 3, 7), permutations((0, 2, 3, 5, 7)), (False, True)):
        d = Differential(range(8), cap=4)
        d.seed([2, 5])
        d.notify(source, [(s, (s % 3) + 1) for s in order], some)
        d.drain()
        cases += 1
    return cases


def randomized():
    total = Counter()
    coverage = Counter()
    seeds = [0, 1, 2, 3, 7, 11, 42, 71, 101, 31337, 65537, 99991]
    for seed in seeds:
        rng = random.Random(seed)
        d = Differential(range(48), cap=4 if seed % 2 else 32)
        serial = 48
        for step in range(900):
            n = len(d.order)
            op = rng.randrange(10)
            if op == 0 and n < 160 or not n:
                pos = rng.choice((0, n, rng.randrange(n+1)))
                d.insert(pos, serial)
                serial += 1
            elif op in (1, 2) and n:
                d.remove(rng.choice(d.order))
            elif op in (3, 4, 5) and n:
                source = rng.choice(d.order)
                owners = rng.choices(d.order, k=rng.choice((1, 2, n, 2*n, 4*n)))
                edges = [(s, rng.randrange(1, 4)) for s in owners]
                rng.shuffle(edges)
                if op == 5 and n < 155:
                    d.deferred(source, list(range(serial, serial+3)), edges, bool(rng.randrange(2)))
                    serial += 3
                else:
                    d.notify(source, edges, bool(rng.randrange(2)))
            elif op == 6:
                d.seed(rng.sample(d.order, rng.randrange(n+1)))
            elif op == 7:
                for _ in range(rng.randrange(1, 6)):
                    d.pop()
            elif op == 8:
                d.enqueue(rng.choice(d.order))
            elif op == 9:
                d.clear()
        d.drain()
        total.update(d.operations)
        for mode, f in d.f.items():
            for k in ("splits", "merges", "redistributions", "batch_commits", "drain_deferred_blocks",
                      "activation_dirty_marks", "activation_deferred_blocks", "activation_interval_range_repairs"):
                coverage[mode + "." + k] += f.c[k]
    assert coverage["eager.splits"] > 0
    assert coverage["batch.batch_commits"] and coverage["drain.drain_deferred_blocks"]
    assert coverage["activation.activation_dirty_marks"] and coverage["interval.activation_interval_range_repairs"]
    return dict(seeds=seeds, operations=dict(total), coverage=dict(coverage))


def structural_cases():
    d = Differential(range(33))
    d.seed([1, 22, 24, 27, 30, 32])
    # Right block begins with 9; deleting below 8 while left has 24
    # redistributes. Further deletion drives total <=24 and merges.
    for sig in range(32, 15, -1):
        d.remove(sig)
    d.drain()
    for f in d.f.values():
        assert f.c["splits"] and f.c["merges"] and f.c["redistributions"], f.c
    results = {"block_mutations":d.counts()}
    d = Differential(range(128))
    # The rank budget is crossed by distant TAIL edges. An earlier-only
    # WATCH must not read a head with a non-Option representation.
    d.notify(64, [(127,TAIL)]*64 + [(0,WATCH),(64,WATCH),(0,WATCH)], None)
    d.drain()
    assert d.f["batch"].c["batch_switches"]
    for f in d.f.values():
        assert f.c["watch_tag_reads"] == 0
    results["watch_earlier_non_option"] = d.counts()
    for action in ("insert","remove","enqueue","notify","fallback","gap","release"):
        d = Differential(range(40), cap=4)
        d.seed([b.slots[0] for b in reversed(list(d.f["eager"].live_blocks()))])
        source = d.pop()
        assert d.f["drain"].dirty_count, action
        if action == "insert":
            d.insert(0, 100)
        elif action == "remove":
            d.remove(0)
        elif action == "enqueue":
            d.enqueue(0)
        elif action == "notify":
            d.notify(source, [(39,TAIL),(source,TAIL)],True)
        elif action == "fallback":
            d.clear()
        elif action == "release":
            for f in d.f.values():
                f.release()
                f.validate()
                assert f.pop() is None
            d.order.clear()
            d.ready.clear()
        else:
            d.drain()
        d.drain()
        for m in ("drain","interval_drain"):
            assert d.f[m].c["drain_flushes"], (action,m)
        results[action] = d.counts()
    return results


def scheduler_lifecycle():
    """Dependency tick scan differential including epoch, rewire and fallback.

    Candidate exact pop order is compared by Differential. Here compare actual
    advances with naive scan of live tails, including stale queued candidates.
    """
    outcomes = []
    for seed in (13, 17, 43, 1009):
        rng = random.Random(seed)
        order = list(range(48))
        clocks = {s: [(rng.randrange(48), rng.randrange(1, 4)) for _ in range(3)] for s in order}
        waits = {s: rng.randrange(3) for s in order}
        # Deterministic callbacks, generated ahead of time so both evaluators
        # see the same instructions independent of candidate visits.
        def plan(tick, s):
            r = random.Random(seed * 100000000 + tick * 10000 + s)
            return r.randrange(2), r.randrange(7), r.randrange(48), r.randrange(1, 4)
        def evaluate(indexed):
            live, graph, channel = list(order), {s:list(e) for s,e in clocks.items()}, dict(waits)
            seen, heads, advanced, nextid, epoch = {}, {}, [], 48, 0
            d = Differential(live, cap=4) if indexed else None
            active = indexed
            for tick in range(1, 17):
                event = tick % 3
                epoch = (epoch + 1) % 4
                if not epoch:
                    seen.clear()
                    epoch = 1
                if active:
                    d.seed([s for s in live if channel[s] == event])
                scan_pos = 0
                while True:
                    if active:
                        s = d.pop()
                        if s is None:
                            break
                        scan_pos = live.index(s)
                    else:
                        if scan_pos >= len(live):
                            break
                        s = live[scan_pos]
                    is_tick = channel[s] == event or any(
                        seen.get(src) == epoch and (mask & TAIL or mask & WATCH and heads.get(src, False))
                        for src, mask in graph[s])
                    if is_tick:
                        advanced.append((tick, s))
                        some, op, target, mask = plan(tick, s)
                        # Retire one earlier source when its edge is consumed.
                        if op == 0 and scan_pos > 0:
                            victim = live[scan_pos-1]
                            for clock in graph.values():
                                clock[:] = [(src, m) for src,m in clock if src != victim]
                            live.remove(victim)
                            graph.pop(victim)
                            channel.pop(victim)
                            seen.pop(victim, None)
                            heads.pop(victim, None)
                            if active:
                                d.remove(victim)
                            scan_pos -= 1
                        # Selector rewire of the transitioning owner's clock.
                        graph[s] = [(target, mask)] if target in live else []
                        seen[s], heads[s] = epoch, bool(some)
                        edges = [(owner, m) for owner in reversed(live) for src,m in graph[owner] if src == s]
                        if op == 1:
                            new = nextid
                            nextid += 1
                            if active:
                                d.deferred(s, [new], edges, bool(some))
                            live.insert(scan_pos, new)
                            channel[new] = (event + 1) % 3
                            graph[new] = [(s, TAIL)]
                            scan_pos += 1
                        elif active:
                            d.notify(s, edges, bool(some))
                        # Force allocation fallback mid-update; scan must resume
                        # after current. Candidate state is discarded permanently.
                        if active and tick == 9:
                            d.clear()
                            for f in d.f.values():
                                f.release()
                                f.validate()
                            active = False
                    scan_pos += 1
            return advanced, live, graph, seen, heads
        scan, candidates = evaluate(False), evaluate(True)
        assert scan == candidates, (seed, scan[0], candidates[0])
        outcomes.append({"seed":seed,"advances":len(scan[0]),"live":len(scan[1])})
    return outcomes


def synthetic_case(n, pattern, fanout=None):
    d = Differential(range(n), validate=False)
    d.reset_counts()
    # First-live pattern matches dense workbook; nonfirst ranks stress batch.
    source = 0 if pattern in ("first_reverse", "first_random", "sparse_first") else n // 4
    later = list(range(source+1, n))
    rng = random.Random(20261203)
    if pattern in ("first_reverse", "nonfirst_reverse", "sparse_first"):
        later.reverse()
    elif pattern in ("first_random", "nonfirst_random", "mixed"):
        rng.shuffle(later)
    elif pattern == "duplicate":
        later = [later[-1]] * len(later)
    elif pattern == "gapped":
        later = later[::96]
    if pattern == "mixed":
        later = later + list(range(source)) + [source] * 10
        rng.shuffle(later)
    if fanout:
        later = later[:fanout]
    masks = [(s, WATCH if pattern == "mixed" and s % 3 == 0 else TAIL) for s in later]
    d.seed([source])
    assert d.pop() == source
    d.notify(source, masks, False)
    d.drain()
    d.check()
    return {"signals": n, "pattern": pattern, "fanout": len(masks), "counts": d.counts()}


def synthetic():
    out = []
    for n in (128, 1024, 8960):
        for pattern in ("first_reverse", "first_random", "nonfirst_reverse", "nonfirst_random",
                        "mixed", "duplicate", "gapped"):
            out.append(synthetic_case(n, pattern))
        for fanout in (1, 4, 8, 16, 32, 64, 128, 256):
            if fanout < n * 3 // 4:
                out.append(synthetic_case(n, "nonfirst_reverse", fanout))
                out.append(synthetic_case(n, "first_reverse", fanout))
    return out


def main():
    p = argparse.ArgumentParser()
    p.add_argument("--output", type=Path, default=Path(__file__).with_name("synthetic-results.json"))
    p.add_argument("--skip-exhaustive", action="store_true")
    args = p.parse_args()
    out = {"exhaustive_cases": None if args.skip_exhaustive else exhaustive(),
           "randomized": randomized(), "structural_cases":structural_cases(), "scheduler_lifecycle": scheduler_lifecycle(),
           "synthetic": synthetic()}
    args.output.write_text(json.dumps(out, indent=2, sort_keys=True)+"\n")
    print("PASS", out["exhaustive_cases"], "exhaustive cases;", out["randomized"]["operations"],
          "; scheduler lifecycles", out["scheduler_lifecycle"], "; synthetic cases", len(out["synthetic"]))


if __name__ == "__main__":
    main()
