import concurrent.futures, hashlib, json, os, pathlib, shlex, subprocess
R=pathlib.Path.cwd();P=R/"experiments/ho-auto-policy";T=pathlib.Path("/tmp/rizzo-native-merge-966f97f/probes");T.mkdir(exist_ok=True)
rows={}
jobs=[]
for kind,source,flags in [
 ("heads",R/"experiments/channel-heads/channel-head-probe.c",["-DRZ_HEAP_CHANNEL_HEADS=1"]),
 *[(f"stable{stable}-heads{heads}",R/"experiments/stable-tail/stable-tail-probe.c",[f"-DRZ_HEAP_STABLE_TAIL={stable}",f"-DRZ_HEAP_CHANNEL_HEADS={heads}"])
  for stable in (1,2) for heads in (0,1)],
 *[(f"block-defer{defer}-single{single}",R/"experiments/ready-blocks/block-probe.c",[f"-DRZ_HEAP_DEFER_BLOCKS={defer}",f"-DRZ_HEAP_STABLE_TAIL={single}"])
   for defer in (0,1) for single in (0,2)]
]:
 for san in (False,True):jobs.append((kind,source,flags,san))
def job(args):
 kind,source,flags,san=args;name=kind+("-san" if san else "-normal");exe=T/name
 opts=["-O1","-g","-fno-omit-frame-pointer","-fno-pie","-no-pie","-fsanitize=address,undefined","-fno-sanitize-recover=all"] if san else ["-O2","-g"]
 cmd=list(map(str,["gcc",*opts,"-include",P/"ho-auto.h","-DRZ_HEAP_SCHEDULER=4",*flags,"-I"+str(R/"src/runtime"),source,"-o",exe,"-lm"]))
 c=subprocess.run(cmd,capture_output=True,text=True)
 if c.returncode:return name,{"command":shlex.join(cmd),"build_status":c.returncode,"stderr":c.stderr}
 r=subprocess.run([exe],capture_output=True,text=True,env=os.environ|{"ASAN_OPTIONS":"halt_on_error=1:detect_leaks=1","UBSAN_OPTIONS":"halt_on_error=1"})
 exe.unlink()
 return name,{"command":shlex.join(cmd),"source_sha256":hashlib.sha256(source.read_bytes()).hexdigest(),"exit":r.returncode,"stdout":r.stdout,"stderr":r.stderr}
with concurrent.futures.ThreadPoolExecutor(1) as pool:
 for name,row in pool.map(job,jobs):
  rows[name]=row;print(name,row.get("exit",row.get("build_status")),flush=True)
  (P/"native-merged-probes.json").write_text(json.dumps(rows,indent=2)+"\n")
assert all(r.get("exit")==0 and not r.get("stderr") for r in rows.values())
