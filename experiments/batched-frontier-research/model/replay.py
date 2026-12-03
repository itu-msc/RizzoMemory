#!/usr/bin/env python3
"""Replay the independently collected workbook traces, no product builds."""
import argparse
import gzip
import hashlib
import json
from pathlib import Path
from check import Differential
from frontier import Block, TAIL, height, size


def read_trace(path):
    with gzip.open(path, "rt") as f:
        rows = [line.split() for line in f]
    return rows


def replay(path):
    rows = read_trace(path)
    assert rows[0][0] == "S"
    root = int(rows[0][1])
    snapshot = []
    i = 1
    while rows[i][0] == "N":
        _, bid, count, mask, parent, left, right, ready = rows[i]
        snapshot.append((int(bid), int(count), int(mask, 16), int(parent),
                         int(left), int(right), int(ready)))
        i += 1
    assert rows[i][0] == "Z" and rows[i+1][0] == "K"
    start_counts = [int(x) for x in rows[i+1][1:]]
    d = Differential(validate=False)
    serial = 0
    for bid, count, *_ in snapshot:
        d.order.extend(range(serial, serial + count))
        serial += count
    for f in d.f.values():
        offset = 0
        for bid, count, mask, *_ in snapshot:
            b = f.blocks[bid] = Block(bid, slots=d.order[offset:offset+count], ready=mask)
            assert not mask, "initial snapshot ready nonempty"
            f.reindex(b)
            offset += count
        f.seq = max(f.blocks)
        f.root = f.blocks[root]
        f.head = f.blocks[snapshot[0][0]]
        for k, (bid, count, mask, parent, left, right, ready) in enumerate(snapshot):
            b = f.blocks[bid]
            b.prev = f.blocks[snapshot[k-1][0]] if k else None
            b.next = f.blocks[snapshot[k+1][0]] if k+1 < len(snapshot) else None
            b.parent, b.left, b.right, b.first = (f.blocks.get(x) for x in (parent, left, right, ready))
        def meta(b):
            if b:
                meta(b.left)
                meta(b.right)
                b.height = 1+max(height(b.left), height(b.right))
                b.size = 1+size(b.left)+size(b.right)
        meta(f.root)
        f.validate()
    d.reset_counts()
    eager = d.f["eager"]

    def sig(b, s):
        return eager.blocks[int(b)].slots[int(s)]

    def count_tuple():
        c = eager.c
        return [c["order_tests"]+c["rank_steps"],
                sum(c[x] for x in ("activation_steps","deactivation_steps","structural_steps","structural_ready_steps","clear_steps")),
                c["activations"], c["deactivations"], c["splits"], c["merges"],
                c["redistributions"], c["block_moves"]]

    expected_pops = updates = 0
    first_edges = 0
    raw_e = raw_r = raw_o = 0
    in_update = False
    current = None
    i += 2
    while i < len(rows):
        row = rows[i]
        tag = row[0]
        if tag == "H":
            assert not in_update
            in_update, current = True, None
            updates += 1
            # Seed enqueue attempts are exactly successful Es preceding first P.
            owners = []
            j = i+1
            while j < len(rows) and rows[j][0] in ("E","R"):
                if rows[j][0] == "E":
                    owners.append(sig(*rows[j][1:3]))
                    raw_e += 1
                else:
                    raw_r += 1
                j += 1
            d.seed(owners)
            i = j
            continue
        if tag == "P":
            current = sig(*row[1:])
            expected_pops += 1
            assert d.pop() == current, (path, row)
        elif tag == "O":
            # Each O loop is contiguous modulo E, R. Trace worker verified
            # every O passes both predicates and implies one enqueue attempt.
            assert current is not None and sig(*row[1:3]) == current
            is_first = d.order[0] == current
            edges = []
            j = i
            while j < len(rows) and rows[j][0] in ("O","E","R"):
                r = rows[j]
                if r[0] == "O":
                    assert sig(*r[1:3]) == current
                    edges.append((sig(*r[3:5]), TAIL))
                    raw_o += 1
                elif r[0] == "E":
                    raw_e += 1
                else:
                    raw_r += 1
                j += 1
            if is_first:
                first_edges += len(edges)
            d.notify(current, edges, False, first_live=is_first)
            i = j
            continue
        elif tag == "D":
            b, s, count, ready = row[1:]
            d.remove(sig(b, s))
            assert len(eager.blocks[int(b)].slots) == int(count)
            assert eager.blocks[int(b)].ready == int(ready,16)
        elif tag == "I":
            b, s, count, ready = row[1:]
            block = eager.blocks[int(b)]
            pos = d.order.index(block.slots[0]) + int(s)
            d.insert(pos, serial)
            serial += 1
            assert len(block.slots) == int(count)
            assert block.ready == int(ready,16)
        elif tag == "C":
            b, s, old, new = row[1:]
            for f in d.f.values():
                assert f.blocks[int(b)].ready == int(new,16), (path, row, f.mode)
        elif tag == "R":
            raw_r += 1
        elif tag == "J":
            assert in_update
            assert d.pop() is None
            d.check()
            for f in d.f.values():
                f.validate()
                assert not f.ready_signals()
            now = [int(x) for x in row[1:]]
            assert count_tuple() == [a-b for a,b in zip(now,start_counts)], (
                path, row, count_tuple(), [a-b for a,b in zip(now,start_counts)])
            in_update = False
        elif tag == "Q":
            now = [int(x) for x in row[1:]]
            assert count_tuple() == [a-b for a,b in zip(now,start_counts)]
        else:
            assert tag in ("B","U","V"), (path, row)
        i += 1

    assert eager.c["enqueues"] == raw_e
    assert eager.c["order_tests"] == raw_o
    assert eager.c["activation_steps"]+eager.c["deactivation_steps"]+eager.c["structural_ready_steps"] == raw_r
    for f in d.f.values():
        f.validate()
    return {"trace": path.name, "sha256": hashlib.sha256(path.read_bytes()).hexdigest(),
            "updates":updates, "pops":expected_pops, "first_live_edges":first_edges,
            "recorded_enqueues":raw_e,"recorded_order_tests":raw_o,"recorded_ready_refreshes":raw_r,
            "operations":dict(d.operations), "counts":d.counts()}


def main():
    p = argparse.ArgumentParser()
    p.add_argument("--traces", type=Path, default=Path(__file__).resolve().parent.parent/"trace")
    p.add_argument("--output", type=Path, default=Path(__file__).with_name("trace-results.json"))
    args = p.parse_args()
    results = [replay(path) for path in sorted(args.traces.glob("*.trace.gz"))]
    assert len(results) == 10, [r["trace"] for r in results]
    args.output.write_text(json.dumps(results, indent=2, sort_keys=True)+"\n")
    for r in results:
        print("PASS", r["trace"], r["updates"], "updates", r["pops"], "pops", r["first_live_edges"], "first-live edges")


if __name__ == "__main__":
    main()
