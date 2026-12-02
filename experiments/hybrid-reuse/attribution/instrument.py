import importlib.util,re,sys,json
from pathlib import Path
root=Path(sys.argv[1]); policy=sys.argv[2]; base=root/policy; t=root.parent
spec=importlib.util.spec_from_file_location("b", root/"experiments/combined-frame/bench.py")
b=importlib.util.module_from_spec(spec);spec.loader.exec_module(b)
tmp=base/"temp.c"; b.frame.instrument_generated(base/"model.c",tmp,policy)
# Map by preserving original C line numbers; prior inserts one dp_mark call after certain lines.
original=(base/"model.c").read_text().splitlines(); prior=tmp.read_text().splitlines()
site_re=re.compile(r"\brz_(reset_object|reset_signal|reuse_object|reuse_signal|destination_reuse_signal|ctor_var|signal_ctor|destination_signal)\(")
sites={}; output=[]; fn=""; i=0
for line in prior:
    if i==len(original) or line!=original[i]:
        assert "dp_mark" in line, (i,line)
        output.append(line);continue
    i+=1
    m=re.fullmatch(r"rz_box_t (\w+)\(.*\) \{",line)
    if m:fn=m[1]
    if site_re.search(line):
        assert len(site_re.findall(line))==1,(i,line)
        sites[i]={"function":fn,"line":i,"operation":site_re.search(line)[1],"code":line.strip()}
        line=site_re.sub(rf"sp_\1({i}, ",line)
    output.append(line)
    if i==1: output.append('#include "site.h"')
assert i==len(original)
p=base/"profile";p.mkdir(exist_ok=True)
(p/"model.c").write_text("\n".join(output)+"\n")
(p/"sites.json").write_text(json.dumps(sites,indent=2))
