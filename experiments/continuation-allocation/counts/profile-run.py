#!/usr/bin/env python3
"""Read-only event counter replays of exact instrumented modules (never timing)."""
import hashlib
import json
from pathlib import Path
import subprocess
import sys

scratch, profile = (Path(p).resolve() for p in sys.argv[1:])
meta = json.loads((profile / "metadata.json").read_text())
mode = meta["profile"]
for name, digest in meta["artifacts"].items():
    assert hashlib.sha256((profile / mode / name).read_bytes()).hexdigest() == digest
for name in ["wasm-counts.json", "native-counts.json"]:
    assert not (profile / name).exists()
with (profile / "wasm-counts.json").open("x") as file:
    subprocess.run(["node", profile / "web/replay-profile.mjs"], stdout=file, check=True)
wasm = json.loads((profile / "wasm-counts.json").read_text())
result = {"metadata": meta, "fixtures": {}, "cases": {}}
for rows in [128, 1280]:
    for scenario in ["dense", "sparse", "switch", "churn", "diamond"]:
        fixture = scratch / "fixtures" / f"{rows}-{scenario}.bin"
        result["fixtures"][fixture.name] = hashlib.sha256(fixture.read_bytes()).hexdigest()
        with fixture.open("rb") as file:
            record = json.loads(subprocess.check_output([profile / mode / "native-profile", "verify"], stdin=file))
        assert record["disposed"]
        before, after = record["before"], record["after"]
        metrics = dict(zip(meta["metrics"], [b-a for a,b in zip(before["metrics"], after["metrics"])], strict=True))
        metrics["rc_mutations"] = metrics["pointer_inc"] + metrics["pointer_dec"] + metrics["parent_zero_writes"]
        sites = {}
        for i, site in meta["locations"].items():
            values = {k: after[k][int(i)]-before[k][int(i)] for k in ["hits", "mallocs", "bytes"]}
            if any(values.values()):
                sites[i] = values
        assert sum(v["mallocs"] for v in sites.values()) == metrics["malloc_calls"]
        assert sum(v["bytes"] for v in sites.values()) == metrics["malloc_requested_bytes"]
        wr = wasm["variants"][mode][f"{rows}/{scenario}"]
        assert record["verifiedBatches"] == wr["batches"]
        assert record["verifiedResetBatches"] == wr["resetBatches"]
        assert record["flags"] & 1 == meta["destination"]
        # Work equivalence, not equivalence of target-specific allocation sizes.
        stats = [b-a for a,b in zip(before["stats"], after["stats"])]
        assert stats[2] == wr["statsDelta"]["steps"]
        assert stats[4] == wr["statsDelta"]["derivedComputations"]
        result["cases"][f"{rows}/{scenario}"] = {"metrics": metrics, "sites": sites, "raw": record}
with (profile / "native-counts.json").open("x") as file:
    json.dump(result, file, indent=2)
    file.write("\n")
