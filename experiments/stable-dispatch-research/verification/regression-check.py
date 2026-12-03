#!/usr/bin/env python3
"""Check archived correctness rows and their correspondence to previous B."""
import gzip
import hashlib
import json
from pathlib import Path
import sys
here=Path(__file__).resolve().parent
e=Path(sys.argv[1]) if len(sys.argv)>1 else here/"regression-evidence"
d=Path(sys.argv[2]) if len(sys.argv)>2 else here/"direct-path"
prior=here.parents[1]/"tail-retention-overhead/verification/regression-evidence"
load=lambda p:json.loads(gzip.decompress((p/"report.json.gz").read_bytes()))
r, probes, b=load(e),load(d),load(prior)
assert r["status"]==probes["status"]==b["status"]=="PASS"
assert (e/"oracle.txt").read_bytes()==(prior/"oracle.txt").read_bytes()
for name in ("int-b.c.gz","off-b.c.gz","heap-b.h.gz"):
    assert gzip.decompress((e/name).read_bytes())==gzip.decompress((prior/name).read_bytes())
assert len(r["rows"])==52 and len(r["commands"])==112
assert len(probes["rows"])==10 and len(probes["commands"])==20
assert all(c["exit"]==0 and not c["stderr"] for report in (r,probes) for c in report["commands"])
groups={}
for row in r["rows"]:
    groups.setdefault(row["label"],{})[row["variant"]]=row
    expected=(e/"oracle.txt").read_bytes()+f'replacement hits={row["replacement_hits"]}\n'.encode()
    assert row["stdout_sha256"]==hashlib.sha256(expected).hexdigest()
assert len(groups)==26
historical={x["label"]:x for x in b["rows"]}
for label, variants in groups.items():
    assert set(variants)=={"b","direct"}
    assert set(variants["b"])==set(variants["direct"])
    assert all(variants["b"][k]==variants["direct"][k] for k in variants["b"] if k not in ("variant","artifacts"))
    if label in historical:
        assert historical[label]["replacement_hits"]==variants["b"]["replacement_hits"]
assert {(x["scheduler"],x["platform"]) for x in probes["rows"]}=={(s,p) for s in range(5) for p in ("native","wasm")}
for row in probes["rows"]:
    assert row["publications"]==38
    assert row["refresh_skips"]==row["survivor_skips"]==(38 if row["scheduler"]>=3 else 0)
print("PASS 26 exact B/direct pair comparisons, 20 pairs also present in historical B; 52 clean execution rows, 10 direct-path probes, 132 clean commands.")
