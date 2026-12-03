#!/usr/bin/env python3
"""Observe actual direct publications using the historical valid-event fixture."""
import gzip
import hashlib
import json
import os
from pathlib import Path
import shutil
import subprocess
import tempfile
import sys
HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[2]
E = Path(sys.argv[1]).resolve() if len(sys.argv)>1 else HERE/"regression-evidence"
out = Path(sys.argv[2]).resolve() if len(sys.argv)>2 else HERE/"direct-path"
out.mkdir()
report={"commands":[],"rows":[]}
env={k:v for k,v in os.environ.items() if not k.startswith("RIZZO_")}
env.update(ASAN_OPTIONS="detect_leaks=1:halt_on_error=1",UBSAN_OPTIONS="halt_on_error=1:print_stacktrace=1")
def run(argv):
    argv=list(map(str,argv))
    p=subprocess.run(argv,env=env,cwd=ROOT,text=True,capture_output=True)
    report["commands"].append(dict(argv=argv,exit=p.returncode,stdout=p.stdout,stderr=p.stderr))
    assert not p.returncode and not p.stderr, (argv,p.returncode,p.stdout,p.stderr)
    return p.stdout
try:
    with tempfile.TemporaryDirectory(prefix="rizzo-direct-hit-check-") as td:
        tmp=Path(td)
        runtime=tmp/"runtime"
        shutil.copytree(ROOT/"src/runtime",runtime)
        (runtime/"heap.h").write_bytes(gzip.decompress((E/"heap-direct.h.gz").read_bytes()))
        (tmp/"model.c").write_bytes(gzip.decompress((E/"int-b.c.gz").read_bytes()))
        for sched in range(5):
            base=E/"indexed-driver.c" if sched in (1,2,3) else ROOT/"experiments/tail-replacement/regression/driver.c"
            source=base.read_text()
            source=source.replace("    unsigned before = replacement_hits;", "    uint64_t direct_before = rz_heap_stats.retained_direct_publications;\n    unsigned before = replacement_hits;")
            source=source.replace("    assert(replacement_hits - before == EXPECT_REPLACEMENT * expected_hits);","    assert(replacement_hits - before == EXPECT_REPLACEMENT * expected_hits);\n    assert(rz_heap_stats.retained_direct_publications - direct_before <= expected_hits);")
            source=source.replace('    puts("retired heap=0 edges=0");', '''    printf("direct=%" PRIu64 " refresh=%" PRIu64 " survivor=%" PRIu64 "\\n",
           rz_heap_stats.retained_direct_publications, rz_heap_stats.retained_refresh_skips,
           rz_heap_stats.retained_survivor_skips);
    puts("retired heap=0 edges=0");''')
            driver=out/f"probe-s{sched}.c"
            driver.write_text(source)
            for platform in ("native","wasm"):
                flags=["-DRZ_HEAP_STATS","-DTEST_SCALAR=1",f"-DRZ_HEAP_SCHEDULER={sched}","-DRZ_HEAP_DESTINATION=1",f"-DRZ_HEAP_DEFER_BLOCKS={int(sched==4)}",f"-DRZ_HEAP_STABLE_TAIL={2 if sched>=3 else 0}","-DRZ_HEAP_CHANNEL_HEADS=0","-DRZ_HEAP_DELAY_FUSION=1","-DRZ_HEAP_TAIL_REPLACEMENT=1","-include",ROOT/"experiments/ho-auto-policy/ho-auto.h",f"-I{runtime}",f"-I{tmp}",driver]
                binary=tmp/f"probe-{sched}"
                if platform=="native":
                    run(["gcc","-std=gnu11","-O0","-g","-fsanitize=address,undefined","-fno-sanitize-recover=all","-fno-omit-frame-pointer","-fno-pie","-no-pie",*flags,"-o",binary,"-lm"])
                    stdout=run([binary])
                else:
                    binary=binary.with_suffix(".js")
                    run(["emcc","-O1","-g","-sASSERTIONS=1","-sEXIT_RUNTIME=1","-sENVIRONMENT=node",*flags,"-o",binary])
                    stdout=run(["node",binary])
                lines=stdout.splitlines(keepends=True)
                directline=next(line for line in lines if line.startswith("direct="))
                actual=tuple(int(field.split("=")[1]) for field in directline.split())
                assert 0<actual[0]<=38
                assert actual[1:]==((actual[0],actual[0]) if sched>=3 else (0,0))
                assert stdout.replace(directline,"")== (E/"oracle.txt").read_text()+"replacement hits=38\n"
                report["rows"].append(dict(scheduler=sched,platform=platform,publications=actual[0],refresh_skips=actual[1],survivor_skips=actual[2],sha256=hashlib.sha256(stdout.encode()).hexdigest()))
                print("PASS",sched,platform,directline.strip(),flush=True)
    report["status"]="PASS"
finally:
    (out/"report.json.gz").write_bytes(gzip.compress(json.dumps(report,indent=2).encode(),mtime=0))
