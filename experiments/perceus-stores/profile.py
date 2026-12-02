#!/usr/bin/env python3
"""Count unchanged-field reuse opportunities in the pinned compiler. No stores are changed."""
import argparse
import hashlib
import importlib.util
import json
import os
from pathlib import Path
import re
import shlex
import subprocess
import sys
import tempfile

sys.dont_write_bytecode = True
HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[1]
BASELINE = "16bcd28cefac5f9456a43ad4cb9b48baab0654bf"
PINNED_COMPILER = "c8de8d30180eda7f103d431254e3522bc41bbfb49962a3ab164fa41abd08f044"
MODES = ("eager", "drop-guided")
PERCEUS = ("off", "drop", "both")
PURE = ("map", "map-int", "append", "reverse", "path", "bst", "from-signal", "to-signal")
REACTIVE = {"mixed": ["mixed",32,0,68], "list-heavy": ["heavy",32,0,128]}
ID = r"\w+"
FUNC = re.compile(r"^rz_box_t (\w+)\(size_t _, rz_box_t\* args\) \{$")
REUSE = re.compile(r"^(\s*)rz_box_t (\w+) = rz_make_ptr\(rz_reuse_object\(rz_unbox_ptr\((\w+)\), (\d+), (\d+), \(rz_box_t\[\]\)\{(.*)\}\)\);$")
RESET = re.compile(r"^(\s*)rz_box_t (\w+) = rz_make_ptr\(rz_reset_object\(rz_unbox_ptr\((\w+)\)\)\);$")
PROJ = re.compile(r"^(\s*)rz_box_t (\w+) = rz_object_get_field\(rz_unbox_ptr\((\w+)\), (\d+)\);$")
INC = re.compile(r"^\s*rz_refcount_inc_box\((\w+)\);$")
HELPER = re.compile(r"^(\s*)if \(rz_perceus_try_drop\((\w+), UINT64_C\(0x([0-9a-f]+)\), true\)\) \{$")
SIMPLE = re.compile(r"\s*(?:rz_refcount_(?:inc|dec)_box\(\w+\);|rz_box_t \w+ = [^;]+;)")
SIGNAL = re.compile(r"rz_reuse_signal\(rz_unbox_ptr\((\w+)\),")

def run(args, **kwargs):
    return subprocess.run([str(x) for x in args], check=True, **kwargs)

def sha(p):
    return hashlib.sha256(p.read_bytes()).hexdigest()

def one(s, a, b):
    assert s.count(a) == 1, a
    return s.replace(a,b)

def uses(lines, name):
    return sum(len(re.findall(r"\b"+re.escape(name)+r"\b",line)) for line in lines)

def evidence(lines, i, start, end, reuse):
    indent, _, token, tag, n, fields = reuse.groups()
    n = int(n)
    # Fields must be exact variables, not equal-by-value aliases or literals.
    # Commas inside constant constructors are conservatively rejected.
    args = fields.split(", ") if fields else []
    if len(args) != n or n > 64:
        return {"reason":"unsupported arguments", "same_mask":0, "narrow_mask":0}
    reset_start, reset_end, owner, mask = None,None,None,0
    for j in range(start,i):
        r = RESET.fullmatch(lines[j])
        if r and r[2] == token and r[1] == indent:
            reset_start, reset_end, owner = j,j,r[3]
        h = HELPER.fullmatch(lines[j])
        if h and h[1] == indent and j>start and lines[j-1] == f"{indent}rz_box_t {token};":
            o, m = h[2], int(h[3],16)
            if lines[j+1:j+3] != [f"{indent}    {token} = {o};", f"{indent}}} else {{"]:
                continue
            k = j+3
            while k<i and INC.fullmatch(lines[k]):
                k+=1
            if lines[k:k+2] == [f"{indent}    {token} = rz_make_ptr(rz_reset_object(rz_unbox_ptr({o})));", f"{indent}}}"]:
                reset_start, reset_end, owner, mask = j-1,k+1,o,m
    if reset_start is None:
        return {"reason":"no same-block reset", "same_mask":0, "narrow_mask":0}
    # One local definition and a sole consumer. A specialized definition
    # has two mutually exclusive assignments to the private token.
    if uses(lines[start:end],token) != (4 if mask else 2):
        return {"reason":"token not private", "same_mask":0, "narrow_mask":0}
    between = lines[reset_end+1:i]
    if any(not SIMPLE.fullmatch(line) or not line.startswith(indent) or line.startswith(indent+" ")
           or "rz_reset_object(" in line or "rz_reuse_" in line or "rz_perceus_try_drop(" in line
           for line in between) or uses(between,owner):
        return {"reason":"non-straight-line reset consumer", "same_mask":0, "narrow_mask":0}
    # Gather a contiguous same-owner projection sequence (inc in off mode).
    projections = {}
    j = reset_start-1
    while j>=start:
        inc = INC.fullmatch(lines[j])
        p = PROJ.fullmatch(lines[j-1 if inc else j])
        if not p or p[1] != indent or p[3] != owner or (inc and inc[1] != p[2]):
            break
        idx = int(p[4])
        if idx in projections:
            return {"reason":"repeated projection", "same_mask":0, "narrow_mask":0}
        projections[idx] = p[2]
        j -= 2 if inc else 1
    same = narrow = 0
    for idx, child in projections.items():
        if idx >= n or args[idx] != child or args.count(child) != 1:
            continue
        # The specific retained child has no use between projection run
        # and consumption, including an increment for an additional alias.
        if uses(between,child):
            continue
        # The original owner may not be read after the reset in this block.
        same |= 1<<idx
        if mask & (1<<idx) and mask < (1<<n):
            narrow |= 1<<idx
    return {"reason":"matched" if same else "no unchanged private projection",
            "same_mask":same,"narrow_mask":narrow,"transfer_mask":mask,
            "owner":owner,"token":token,"projections":projections,
            "source_first_line":j+2,"witness":lines[j+1:i+1]}

def generated(src, dest, probe):
    lines = src.read_text().splitlines()
    sites = []
    start = 0
    name = None
    for i,line in enumerate(lines):
        f = FUNC.fullmatch(line)
        if f:
            start,name = i,f[1]
            end = next(j for j in range(i+1,len(lines)) if lines[j] == "}")
        r = REUSE.fullmatch(line)
        if not r:
            continue
        d = evidence(lines,i,start,end,r)
        sites.append({"id":len(sites),"function":name,"line":i+1,
                      "tag":int(r[4]),"arity":int(r[5]),"generated_c":line,**d})
    assert len(sites)<4096
    byline = {s["line"]:s for s in sites}
    output = []
    for i,line in enumerate(lines,1):
        if probe and i in byline:
            s = byline[i]
            line = line.replace("rz_reuse_object(",f"store_observe({s['id']}, UINT64_C({s['same_mask']}), UINT64_C({s['narrow_mask']}), ",1)
        line = SIGNAL.sub(r"rz_reuse_signal(store_signal_token(rz_unbox_ptr(\1)),",line)
        line = line.replace("rz_refcount_inc_box(","pc_gen_inc(").replace("rz_refcount_dec_box(","pc_gen_dec(").replace("rz_reset_object(","pc_gen_reset(")
        output.append(line)
    dest.write_text("\n".join(output)+"\n")
    return sites

def runtime(archive, tmp):
    spec = importlib.util.spec_from_file_location("prior", archive/"experiments/perceus/bench.py")
    bench = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(bench)
    bench.instrument_runtime(tmp)
    h = tmp/"core.h"
    s = h.read_text()
    s = one(s,"X(ordinary_alloc) X(ordinary_free) X(ordinary_reuse)",
        "X(ordinary_alloc) X(ordinary_free) X(ordinary_reuse) X(store_runtime_ordinary) "
        "X(store_runtime_ordinary_fields) X(store_runtime_nonordinary) X(store_runtime_null) "
        "X(store_signal_ordinary) X(store_signal_nonordinary) X(store_signal_null)")
    s = one(s,"/* reuse-shared */\n    if(obj == NULL)",
        """/* reuse-shared */
    if (!obj) ++pc.store_runtime_null;
    else if (obj->header.obj_type == RZ_OBJECT) {
        ++pc.store_runtime_ordinary;
        pc.store_runtime_ordinary_fields += num_fields;
    } else ++pc.store_runtime_nonordinary;
    if(obj == NULL)""")
    s = one(s,"static void pc_clear(void) {",
        (HERE/"hooks.h").read_text()+"""
static rz_object_t *store_signal_token(rz_object_t *obj) {
    if (!obj) ++pc.store_signal_null;
    else if (obj->header.obj_type == RZ_OBJECT) ++pc.store_signal_ordinary;
    else ++pc.store_signal_nonordinary;
    return obj;
}
static void pc_clear(void) {
    memset(store_sites,0,sizeof(store_sites));
    store_malloc_calls = store_free_calls = 0;""")
    s = one(s,'printf("\\"sites\\":{");',
        'printf("\\"runtime_malloc\\":%llu,\\"runtime_free\\":%llu,",store_malloc_calls,store_free_calls);\n    printf("\\"sites\\":{");')
    s = one(s,'printf("}}}");','printf("},\\"store_sites\\":{"); store_print(); printf("}}}");')
    h.write_text(s)
    h=tmp/"allocation.h"
    s=h.read_text()
    s=one(s,"#define rz_malloc(size) malloc(size)\n#define rz_free free",
        """static unsigned long long store_malloc_calls, store_free_calls;
static void *store_malloc(size_t n) { ++store_malloc_calls; return malloc(n); }
static void store_free(void *p) { if (p) ++store_free_calls; free(p); }
#define rz_malloc(size) store_malloc(size)
#define rz_free store_free""")
    h.write_text(s)

def delta(a,b):
    return {k:delta(v,b.get(k,{})) if isinstance(v,dict) else v-b.get(k,0) for k,v in a.items()}

def without_probe(data):
    if isinstance(data,dict):
        return {k:without_probe(v) for k,v in data.items() if k!="store_sites"}
    return data

def summary(counts, witnesses):
    sites = counts["store_sites"]
    sums = {k:sum(x[k] for x in sites.values()) for k in
            ("attempts","null_token","nonordinary","ordinary","layout_mismatch","ordinary_fields",
             "potential_fields","narrow_fields","potential_hits","narrow_hits")}
    assert sums["attempts"]==sums["null_token"]+sums["nonordinary"]+sums["ordinary"]
    assert sums["ordinary"]<=counts["store_runtime_ordinary"]
    assert sums["ordinary_fields"]<=counts["store_runtime_ordinary_fields"]
    assert sums["null_token"]<=counts["store_runtime_null"]
    assert sums["nonordinary"]<=counts["store_runtime_nonordinary"]
    assert sums["narrow_hits"]<=sums["potential_hits"]<=sums["ordinary"]
    assert sums["narrow_fields"]<=sums["potential_fields"]<=sums["ordinary_fields"]
    for group, mask in (("potential", "same_mask"), ("narrow", "narrow_mask")):
        candidates = [sites.get(str(s["id"]),{}) for s in witnesses if s[mask]]
        for k in ("attempts","null_token","nonordinary","ordinary","layout_mismatch"):
            sums[f"{group}_candidate_{k}"] = sum(x.get(k,0) for x in candidates)
    return sums

def main():
    p=argparse.ArgumentParser(description=__doc__)
    p.add_argument("--output",required=True,type=Path)
    p.add_argument("--compiler",type=Path,help="Previously recorded pinned compiler executable (hash checked)")
    p.add_argument("--sanitize",action="store_true")
    a=p.parse_args()
    if a.output.exists(): p.error("output exists")
    cc=shlex.split(os.environ.get("CC","cc"))
    flags=["-std=c11","-O2","-DRZ_HEAP_SCHEDULER=4","-DRZ_HEAP_DESTINATION=0","-DDP_PROFILE"]
    if a.sanitize:
        flags += ["-O1","-g","-fsanitize=address,undefined","-fno-sanitize-recover=all","-fno-omit-frame-pointer","-fno-pie","-no-pie"]
    result={"baseline":BASELINE,"cc":run([*cc,"--version"],capture_output=True,text=True).stdout.splitlines()[0],
            "flags":flags,"variants":{},"cases":{},"digests":{},"reactive_arguments":REACTIVE}
    with tempfile.TemporaryDirectory(prefix="perceus-stores-") as name:
        td=Path(name); archive=td/"pinned"; archive.mkdir()
        tarfile=td/"source.tar"
        run(["git","archive","-o",tarfile,BASELINE,"src","dune-project","rizzoc.opam",
             "experiments/perceus","experiments/destination-passing"],cwd=ROOT)
        run(["tar","-xf",tarfile,"-C",archive])
        if a.compiler:
            exe=a.compiler.resolve()
            assert sha(exe)==PINNED_COMPILER, "compiler hash differs from pinned counts.json"
            compiler=[exe]
        else:
            compiler=["opam","exec","--","dune","exec","--disable-promotion","rizzoc","--"]
        result["compiler_command"]=[str(x) for x in compiler]
        result["compiler_sha256"]=sha(exe) if a.compiler else None
        result["pinned_archive_sha256"]=sha(tarfile)
        prior=archive/"experiments/perceus"
        dp=archive/"experiments/destination-passing"
        sources=[archive/"src/test/scheduler_model.rizz",dp/"model.rizz",prior/"model.rizz",HERE/"model.rizz"]
        source=one(sources[0].read_text(),"fun entry _ = retain_scheduler_model (scheduler_model, scheduler_fields, scheduler_reuse)","")
        source+="\n"+"\n".join(x.read_text() for x in sources[1:])
        source+="\nfun entry _ = retain_scheduler_model (scheduler_model, dp_mk, dp_map, dp_heavy, pc_map, pc_map_int, pc_append, pc_reverse, store_update, store_leftmost, store_from_signal, store_signal, scheduler_reuse)\n"
        model=td/"model.rizz"; model.write_text(source)
        result["model_sha256"]=sha(model)
        result["experiment_sha256"]={f.name:sha(f) for f in (HERE/"profile.py",HERE/"model.rizz",HERE/"driver.c",HERE/"hooks.h")}
        result["pinned_inputs_sha256"]={str(f.relative_to(archive)):sha(f) for f in (*sources[1:3],prior/"bench.py",prior/"profile.py",prior/"profile.h",prior/"hooks.h",prior/"driver.c",dp/"driver.c",archive/"dune-project",archive/"rizzoc.opam",*(f for f in sorted((archive/"src").rglob("*")) if f.is_file()))}
        runtime(archive,td/"runtime")
        oracle, sep, _= (prior/"driver.c").read_text().partition("int main(int argc, char **argv) {")
        assert sep
        (td/"pure_oracles.h").write_text(oracle)
        for mode in MODES:
            for perceus in PERCEUS:
                variant=f"{mode}-{perceus}"; work=td/variant; work.mkdir()
                cmd=[*compiler,"--reuse-mode",mode,"--perceus",perceus,"--print-ast:rc","--overwrite-stdpath",archive/"src/stdlib",model,"-o",work/"model"]
                with (work/"rc.txt").open("w") as out:
                    run(cmd,cwd=archive,stdout=out)
                if not a.compiler:
                    result["compiler_sha256"]=sha(archive/"_build/default/src/bin/main.exe")
                rc=re.sub(r"\x1b\[[0-9;]*m","",(work/"rc.txt").read_text())
                snippets={}
                for fn in ("list_append","list_reverse_acc","list_map","store_leftmost","store_update","store_from_signal","scheduler_reuse"):
                    match=re.search(rf"(?m)^([^\n]*\nfun {fn}\([^\n]*\n(?:[ \t]+[^\n]*\n)+)",rc)
                    assert match,fn
                    snippets[fn]=match[1]
                cases={**{f"{c}-{s}":[c,s] for c in PURE for s in ("unique","shared")},**REACTIVE}
                profiles={}
                for probe in (False,True):
                    folder=work/("probe" if probe else "control"); folder.mkdir()
                    sites=generated(work/"model.c",folder/"model.c",probe)
                    for kind,driver in (("pure",HERE/"driver.c"),("reactive",dp/"driver.c")):
                        run([*cc,*flags,f"-I{folder}",f"-I{td/'runtime'}",f"-I{td}",driver,"-o",folder/kind,"-lm"])
                    for label,args in cases.items():
                        data=json.loads(run([folder/("reactive" if label in REACTIVE else "pure"),*args],capture_output=True,text=True).stdout)
                        if label in REACTIVE:
                            assert data.pop("step_ns")==0 and data["teardown"]["signals"]==0
                        assert result["digests"].setdefault(label,data["digest"])==data["digest"],label
                        if not probe:
                            profiles[label]=data
                            continue
                        assert without_probe(data)==without_probe(profiles[label]),(variant,label,"probe changes baseline")
                        counts=(delta(data["events"]["profile"]["counts"],data["setup"]["profile"]["counts"])
                                if label in REACTIVE else data["profile"]["counts"])
                        
                        try: totals=summary(counts, sites)
                        except AssertionError:
                            print(variant,label,counts,flush=True); raise
                        assert totals["narrow_hits"]<=counts["specialized_reset_hits"]
                        result["cases"].setdefault(label,{})[variant]={"data":data,"scope_counts":counts,
                            "summary":totals,"control_counts_equal":True}
                result["variants"][variant]={"generated_c_sha256":sha(work/"model.c"),"sites":sites,"rc_snippets":snippets,
                    "static_ordinary_reuse_sites":len(sites),
                    "static_projected_candidates":sum(s["same_mask"] != 0 for s in sites),
                    "static_narrow_candidates":sum(s["narrow_mask"] != 0 for s in sites)}
                print(variant,len(cases),"cases passed with matched control counts",flush=True)
    a.output.write_text(json.dumps(result,indent=2)+"\n")
if __name__=="__main__":
    main()
