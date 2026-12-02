"""Manually select branches from eager linked Perceus benchmark disassembly.
Count instructions on a single Cons invocation, excluding recursive calls.
Each call instruction is counted; callees separately counted only where noted.
No executable is run."""
from pathlib import Path
import re
d=Path(__file__).parent/'perceus'
def func(mode,name):
 s=(d/f'eager-{mode}'/'driver.asm').read_text()
 m=re.search(r'^([0-9a-f]+) <'+re.escape(name)+r'>:\n(.*?)(?=\n\n|\Z)',s,re.M|re.S)
 a=[]
 for line in m[2].splitlines():
  x=re.match(r'\s*([0-9a-f]+):\t(?:[0-9a-f]{2} )+\s+\t?(\S+)(?:\s+(.*))?$',line)
  if x:a.append((int(x[1],16),x[2],x[3] or ''))
 return a
def path(mode,name,taken,repeat=None):
 a=func(mode,name); index={x[0]:i for i,x in enumerate(a)}
 i=0; out=[]; count={}
 while True:
  addr,op,args=a[i]; out.append((addr,op,args))
  if op=='ret':break
  if op.startswith('j'):
   n=count.get(addr,0);count[addr]=n+1
   if op=='jmp' or addr in taken or (repeat and addr in repeat and n<repeat[addr]):
    i=index[int(args.split()[0],16)];continue
  i+=1
  assert len(out)<1000
 return len(out),sum(x[1].startswith('j') and x[1]!='jmp' for x in out),sum(x[1]=='jmp' for x in out),sum(x[1]=='call' for x in out)
def p(mode,name,*taken,repeat=None):
 return path(mode,name,set(taken),repeat)
for mode in ('off','drop'):
 for head in ('int','str'):
  for sharing in ('unique','shared'):
   if mode=='off':
    sel=([0x8efc] if head=='int' else [])+([0x8f98] if sharing=='shared' else [])
    ma=p(mode,'rizz_list_map',*sel)
    if sharing=='unique':
     # The head branch location repeats; take it only on first pass for int.
     reset=p(mode,'rz_reset_object',repeat={0x688a:1,**({0x6877:1} if head=='int' else {})})
     helper=(0,0,0,0)
     dec=p(mode,'rz_refcount_dec',0x63ba)
     dec_times=1 if head=='int' else 2
    else:
     reset=p(mode,'rz_reset_object',0x6853);helper=(0,0,0,0)
     dec=p(mode,'rz_refcount_dec',0x63ba);dec_times=1
   else:
    if sharing=='unique':
     ma=p(mode,'rizz_list_map',0x8d05)
     reset=(0,0,0,0);helper=p(mode,'rz_perceus_try_drop.isra.0',0x719e)
     dec=(0,0,0,0);dec_times=0
    else:
     ma=p(mode,'rizz_list_map',0x8d40,0x8d95,*([0x8d10] if head=='int' else []))
     reset=p(mode,'rz_reset_object',0x76c3)
     helper=p(mode,'rz_perceus_try_drop.isra.0',0x719e,0x71ba)
     dec=p(mode,'rz_refcount_dec',0x675a);dec_times=1
   total=tuple(x+y+z+w*dec_times for x,y,z,w in zip(ma,reset,helper,dec))
   print(mode,head,sharing,'map',ma,'reset',reset,'helper',helper,'dec',dec, 'dec_times',dec_times,'sum',total)
