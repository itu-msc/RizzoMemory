#!/usr/bin/env python3
"""Apply the retained branch to the allocation study's disposable counted copy."""
import ast
import hashlib
import json
from pathlib import Path
import shutil
import subprocess
import sys

here = Path(__file__).resolve().parent
baseline, target = map(lambda x: Path(x).resolve(), sys.argv[1:3])
shutil.copytree(baseline, target)
core = target / "profile-runtime/core.h"
s = core.read_text()
# Extract the actual patch's new branch and add one instrumentation increment.
branch = "\n".join(line[1:] for line in (here/"retained-capture.patch").read_text().splitlines()
                   if line.startswith("+") and not line.startswith("+++"))
assert branch.startswith("    if (f.kind == RZ_BOX_PTR") and branch.endswith("    }")
branch = branch.replace("        rz_function_t *fun", "        ++dp.callback1_hits;\n        rz_function_t *fun")
key = "    ++dp.callback1_fallbacks;"
assert s.count(key) == 1
core.write_text(s.replace(key, branch+"\n"+key))
orig_cmds = (baseline/"commands.txt").read_text().splitlines()
commands = [[arg.replace(str(baseline), str(target)) for arg in ast.literal_eval(line)]
            for line in orig_cmds[1:]]
(target/"commands.txt").write_text("\n".join(repr(c) for c in commands)+"\n")
for cmd in commands:
    subprocess.run(cmd, cwd=target, check=True, stdout=sys.stderr)
result = subprocess.check_output(["node", str(target/"web/replay-profile.mjs")], cwd=target)
(target/"results.json").write_bytes(result)
old = json.loads((baseline/"results.json").read_text())
new = json.loads(result)
assert old["metadata"] == new["metadata"]
print("Generated C SHA-256:", new["metadata"]["generated_sha256"])
site, = [k for k,v in new["metadata"]["locations"].items()
         if "generated:415:rizz_map:" in v and "rz_apply1_retained" in v]
assert new["metadata"]["locations"][site].endswith(
    "rz_box_t rizz_var94 = rz_apply1_retained(rizz_f, rizz_sig_head86);")
assert hashlib.sha256((target/"spreadsheet.c").read_bytes()).hexdigest() == new["metadata"]["generated_sha256"]
for mode, scenarios in old["variants"].items():
    for scenario, a in scenarios.items():
        b = new["variants"][mode][scenario]
        for field in ("sha256", "statsDelta", "disposed", "liveRequestedBytes", "indexDelta", "destination"):
            assert a.get(field) == b.get(field), (mode, scenario, field)
        if mode == "js":
            continue
        changes = {k:b["metrics"][k]-v for k,v in a["metrics"].items()}
        changes = {k:v for k,v in changes.items() if v}
        if scenario == "dense":
            for k in ("pointer_inc", "pointer_dec", "pap_inc", "pap_dec",
                      "box_inc_calls", "callback1_fallbacks"):
                assert changes[k] == -16640, (mode,k,changes)
            assert changes["callback1_hits"] == 16640
            assert changes["rc_mutations"] == -33280
            assert a["sites"][site] == b["sites"][site] == {"hits": 16640, "mallocs": 0, "bytes": 0}
            assert a["extra"]["retained_saturated_captured"] == 16640
            assert b["extra"]["retained_saturated_captured"] == 0
        else:
            assert not changes and a["extra"] == b["extra"] and a["sites"] == b["sites"]
        for k in ("malloc_calls","malloc_requested_bytes","free_calls","free_requested_bytes","pap_alloc","pap_free","pap_bytes"):
            assert a["metrics"][k] == b["metrics"][k], (mode,scenario,k)
        print(mode,scenario, "RC:",a["metrics"]["rc_mutations"],"->",b["metrics"]["rc_mutations"],
              "malloc:",a["metrics"]["malloc_calls"],"->",b["metrics"]["malloc_calls"],
              "bytes:",a["metrics"]["malloc_requested_bytes"],"->",b["metrics"]["malloc_requested_bytes"],
              "metric changes:",json.dumps(changes,sort_keys=True))
for p in (target/"profile-runtime/core.h",target/"spreadsheet.c",
          *sorted(target.glob("*/spreadsheet-counted.wasm")), *sorted(target.glob("*/spreadsheet-counted.mjs"))):
    print(hashlib.sha256(p.read_bytes()).hexdigest(),p)
