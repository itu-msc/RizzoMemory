#!/usr/bin/env python3
"""Check local profile switch independence without taking timing samples."""
import hashlib
import json
import os
from pathlib import Path
import subprocess
import tempfile

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[1]
WRAPPER = HERE / "profile-run.sh"
COMPILER = ROOT / "_build/default/src/bin/main.exe"
src = ROOT / "experiments/list-performance/compiler-regression.rizz"
env = {k:v for k,v in os.environ.items() if not k.startswith(("RZ_", "RIZZO_", "EMCC"))}
names = ("SCHEDULER", "DESTINATION", "DEFER_BLOCKS", "STABLE_TAIL", "CHANNEL_HEADS", "DESTINATION_HO")
cases = [
    ("ready", {}, [], (4,1,1,2,0,1)),
    ("delta", {}, [], (3,1,0,2,0,0)),
    ("scan", {}, [], (0,1,0,0,0,0)),
    ("ready", {"RZ_HEAP_DESTINATION_HO":"0"}, [], (4,1,1,2,0,0)),
    ("ready", {"RZ_HEAP_DESTINATION":"0"}, [], (4,0,1,2,0,0)),
    ("ready", {"RZ_HEAP_DEFER_BLOCKS":"0", "RZ_HEAP_STABLE_TAIL":"0", "RZ_HEAP_CHANNEL_HEADS":"1"}, [], (4,1,0,0,1,1)),
    ("ready", {}, ["-DRZ_HEAP_DESTINATION_HO=0"], (4,1,1,2,0,0)),
    ("ready", {}, ["-D", "RZ_HEAP_DESTINATION=0"], (4,0,1,2,0,0)),
    ("scan", {"RZ_HEAP_DESTINATION_HO":"1"}, [], (0,1,0,0,0,1)),
]
def run(args, e=env):
    return subprocess.check_output(list(map(str,args)),cwd=ROOT,env=e,text=True)
results = {"compiler_sha256":hashlib.sha256(COMPILER.read_bytes()).hexdigest(),"macros":[]}
for profile, overrides, flags, expected in cases:
    for cc in ("gcc","emcc"):
        if cc == "emcc" and not any((Path(p)/"emcc").is_file() for p in env["PATH"].split(os.pathsep)):
            continue
        cmd = ["gcc"] if cc == "gcc" else ["bash","-c",'exec "$EMCC" "$@"',"profile-emcc"]
        output = run([WRAPPER,profile,*cmd,*flags,"-dM","-E","-x","c","/dev/null"], {**env,**overrides})
        defines = dict(line.split()[1:3] for line in output.splitlines() if line.startswith("#define RZ_HEAP_") and len(line.split())==3)
        got = tuple(int(defines["RZ_HEAP_"+name]) for name in names)
        assert got == expected,(profile,cc,got,expected)
        results["macros"].append(dict(profile=profile,cc=cc,overrides=overrides,flags=flags,expected=expected,actual=got))
with tempfile.TemporaryDirectory(prefix="rizzo-candidate-profile-") as tmp:
    d=Path(tmp)
    for mode,overrides,flags in [
        ("lean",{},["--reuse-mode","hybrid","--perceus","off","--list-performance","both","--typed-backend","off"]),
        ("all",{"RIZZO_PERCEUS":"both-stores","RIZZO_TYPED_BACKEND":"int"},["--reuse-mode","hybrid","--perceus","both-stores","--list-performance","both","--typed-backend","int"]),
        ("off",{"RIZZO_REUSE_MODE":"eager","RIZZO_LIST_PERFORMANCE":"off"},["--reuse-mode","eager","--perceus","off","--list-performance","off","--typed-backend","off"]),
    ]:
        run([WRAPPER,"ready",COMPILER,"--overwrite-stdpath",ROOT/"src/stdlib",src,"-o",d/(mode+"-profile")],{**env,**overrides})
        run([COMPILER,*flags,"--overwrite-stdpath",ROOT/"src/stdlib",src,"-o",d/(mode+"-explicit")])
        a=(d/(mode+"-profile.c")).read_bytes()
        assert a==(d/(mode+"-explicit.c")).read_bytes()
        results[mode]={"c_sha256":hashlib.sha256(a).hexdigest(),"matches":True}
    # The ready profile supplies hybrid/off/both/off in the environment.
    # Give conflicting explicit CLI values, and compare to a clean invocation.
    flags=["--reuse-mode","eager","--perceus","both-stores","--list-performance","off","--typed-backend","int"]
    run([WRAPPER,"ready",COMPILER,*flags,"--overwrite-stdpath",ROOT/"src/stdlib",src,"-o",d/"override"])
    run([COMPILER,*flags,"--overwrite-stdpath",ROOT/"src/stdlib",src,"-o",d/"explicit"])
    a=(d/"override.c").read_bytes()
    assert a==(d/"explicit.c").read_bytes()
    results["cli_overrides_profile"]={"flags":flags,"c_sha256":hashlib.sha256(a).hexdigest(),"matches":True}
print(json.dumps(results,indent=2))
