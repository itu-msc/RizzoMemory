#!/usr/bin/env python3
"""Cross-check fresh verification records against the previous accepted oracles."""
import collections, gzip, hashlib, json, re
from pathlib import Path
HERE = Path(__file__).resolve().parent
repo=HERE.parents[2]
scratch=Path((HERE/"scratch-path.txt").read_text().strip())
def read(p): return json.load(gzip.open(p) if p.suffix==".gz" else open(p))
def sha(b): return hashlib.sha256(b).hexdigest()
def digest(p): return sha(p.read_bytes())
def check_exit(name): assert (HERE/(name+".exit")).read_text().strip()=="0",name
summary={"suites":{},"scheduler":{},"focused":{},"indexed":{},"compare":{}}
for rev,count in (("07cd286",194),("7f8980f",187),("966f97f",187)):
    for profile in (("default","dense") if rev=="07cd286" else ("default",)):
        name=rev+"-"+profile
        check_exit(name)
        log=(HERE/(name+".log")).read_text()
        assert re.search(rf"Test Successful in [0-9.]+s\. {count} tests run\.",log),name
        assert log.count("[OK]")==count
        summary["suites"][name]=count
    assert len((HERE/(rev+"-suite-list.txt")).read_text().splitlines())==count
old=(HERE/"7f8980f-suite-list.txt").read_text().splitlines()
assert old==(HERE/"966f97f-suite-list.txt").read_text().splitlines()
new=(HERE/"07cd286-suite-list.txt").read_text().splitlines()
assert set(old)<=set(new) and len(set(new)-set(old))==7
summary["additional_cases"]=sorted(set(new)-set(old))
assert len((HERE/"dense-cc.log").read_text().splitlines())==30

archived=read(repo/"experiments/ho-auto-policy/native-merged-scheduler.json.gz")
old=archived["rows"]["hybrid-all/san/0"]["runs"]["auto"]
expect=old["traces"]
for profile in ("default","dense"):
    for mode in ("production","sanitize"):
        name=f"scheduler-{profile}-{mode}"
        check_exit(name)
        log=(HERE/(name+".log")).read_text()
        assert len(re.findall(r"^Native (\S+) configuration: ",log,re.M))==27
        assert re.search(r"^Destination passing and effect output checks passed",log,re.M)
        assert re.search(r"^Deterministic traces and nested step rejection passed", log,re.M)
        assert len(re.findall(r"^.* churn passed in modes .* with seed \d+ and 20000 inputs\.$",log,re.M))==3
        groups=collections.defaultdict(list)
        for h, filename in re.findall(r"^([a-f0-9]{64})\s+\S+/(trace-\S+|effect-\S+)$", log,re.M):
            groups[filename].append(h)
        traces={k:v for k,v in groups.items() if k.startswith("trace-")}
        effects={k:v for k,v in groups.items() if k.startswith("effect-")}
        assert len(traces)==len(effects)==27
        for hashes in traces.values():
            assert hashes==list(expect.values()), hashes
        for hashes in effects.values():
            assert hashes==[old["effect_sha256"]]
        summary["scheduler"][name]={"modes":27,"seeds":[1,2654435769,3735928559],"inputs_per_seed":20000,"trace_sha256":expect,"effect_sha256":old["effect_sha256"],"archived_trace_match":True}

# The dense generated source archive must match its standard-scheduler logs,
# and record whether the new certificate functions were emitted.
dense_generated={}
for filename in ("scheduler_model.c","destination-test-generated.c"):
    source=gzip.decompress((HERE/("dense-"+filename+".gz")).read_bytes())
    for profile in ("production","sanitize"):
        log=(HERE/("scheduler-dense-"+profile+".log")).read_text()
        assert re.search(rf"^{sha(source)}\s+\S+/{re.escape(filename)}$",log,re.M)
    assert b"RZ_DELAY_FUSION_METADATA" in source
    assert b"RZ_TAIL_REPLACEMENT_METADATA" not in source
    dense_generated[filename]={"sha256":sha(source),"delay_fusion_metadata":True,"tail_replacement_metadata":False}
summary["dense_generated"]=dense_generated

for label,original_path,report_name,count in (
       ("continuation-allocation","continuation-allocation/regression/evidence/report.json","report.json",16),
       ("scalar-continuations","scalar-continuations/automatic-regression/evidence/report.json.gz","report.json.gz",16),
       ("tail-replacement","tail-replacement/regression/evidence/report.json.gz","report.json.gz",32)):
    old=read(repo/"experiments"/original_path)
    old_rows={r["label"]:r for r in old.get("rows",old.get("variants"))}
    for platform,suffix in (("native",""),("wasm","-wasm")):
        name=label+suffix
        check_exit(name)
        result=read(HERE/name/report_name)
        rows=result.get("rows",result.get("variants"))
        assert result["status"]=="PASS" and len(rows)==count
        for c in result["commands"]:
            assert c["exit"]==0 and not c["stderr"]
        for row in rows:
            prior=old_rows[row["label"]]
            assert row["output_sha256"]==prior["output_sha256"],row
            for k in ("fusion_hits","replacement_hits"):
                if k in row: assert row[k]==prior[k]
        summary["focused"][name]={"rows":count,"all_previous_output_hashes_equal":True,"all_commands_ok_and_stderr_empty":True}
        if "oracle_sha256" in result:
            assert result["oracle_sha256"]==old["oracle_sha256"]
            assert digest(HERE/name/"oracle.txt")==result["oracle_sha256"]
            summary["focused"][name]["oracle_sha256"]=result["oracle_sha256"]
        if "generated_c_sha256" in result:
            assert sha(gzip.decompress((HERE/name/"generated.c.gz").read_bytes()))==result["generated_c_sha256"]
            assert result["generated_c_sha256"]==old["generated_c_sha256"]
        for variant in result.get("source_variants",[]):
            gen=(variant["mode"]+"-"+variant["typed"] if "typed" in variant else variant["mode"])+".c.gz"
            assert sha(gzip.decompress((HERE/name/gen).read_bytes()))==variant["generated_sha256"]
        if "source_variants" in result:
            summary["focused"][name]["generated_c_hashes"]=[r["generated_sha256"] for r in result["source_variants"]]

for label,count in (("indexed-retention",20),("indexed-retention-wasm",7)):
    check_exit(label)
    result=read(HERE/(label+".json.gz"))
    assert result["status"]=="PASS" and len(result["rows"])==count
    for c in result["commands"]:
        assert c["exit"]==0 and not c["stderr"]
    assert {r["scheduler"] for r in result["rows"]}==set(range(5))
    assert {r["ho"] for r in result["rows"]}=={"auto","0","1"}
    assert all(r["replacement_hits"]==38 for r in result["rows"])
    expected=(HERE/"tail-replacement/oracle.txt").read_bytes()
    assert all(r["output_sha256"]==sha(expected+(b"replacement hits=38\n" if label.endswith("wasm") else b"")) for r in result["rows"])
    summary["indexed"][label]={"rows":count,"schedulers":[0,1,2,3,4],"ho":["0","1","auto"],"hits_each":38,"all_commands_ok_and_stderr_empty":True,"oracle_sha256":sha(expected)}

check_exit("compare")
d=read(HERE/"compare.json.gz")
assert d["status"]=="PASS"
assert len(d["raw"])==172 and len(d["preprocessed"])==688
assert all(r["metadata_stripped_identical"] for r in d["raw"])
assert all(r["normalized_identical"] for r in d["preprocessed"])
summary["compare"]={"raw_pairs":172,"raw_exact":sum(r["raw_identical"] for r in d["raw"]),"raw_metadata_only":sum(not r["raw_identical"] for r in d["raw"]),"preprocessed_pairs":688,"preprocessed_exact":sum(r["raw_identical"] for r in d["preprocessed"]),"preprocessed_normalized":sum(r["normalized_identical"] for r in d["preprocessed"])}
for line in (HERE/"compiler-pins.sha256").read_text().splitlines():
    checksum,rel=line.split("  ",1)
    assert digest(scratch/rel)==checksum
summary["status"]="PASS"
(HERE/"summary.json").write_text(json.dumps(summary,indent=2)+"\n")
print("PASS: full suite membership, scheduler traces, historical focused outputs, active indexed controls, C compatibility, compiler pins")
