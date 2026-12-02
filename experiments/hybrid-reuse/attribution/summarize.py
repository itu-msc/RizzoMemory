import csv,json,pathlib,gzip
root=pathlib.Path(__file__).parent
original=json.load(gzip.open(root/'old/experiments/combined-frame/results/native-counts.json.gz'))
names='calls unique shared reused mallocs stages rc_one rc_two rc_three rc_more rc_nonpositive field0_scalar field0_unique field0_shared field1_scalar field1_unique field1_shared'.split()
out=(root/'sites-events.tsv').open('w')
w=csv.writer(out,delimiter='\t');w.writerow(['revision','policy','mode','workload','line','function','operation','code',*names])
for ver in ['old','new']:
 for dest in [0,1]:
  for g in [32,1]:
   results=[]
   for pol in ['eager','drop-guided']:
    mode='4-defer-single-dest' if dest else '4'; workload='dashboard-'+('sparse' if g==32 else 'dense')
    d=root/ver/pol/'profile';sites=json.loads((d/'sites.json').read_text())
    j=json.loads((d/f'{dest}-{g}.json').read_text()); a=j['setup']['profile']['counts']; b=j['events']['profile']['counts']
    dd={k:b[k]-a[k] for k in b if isinstance(b[k],int)}
    ref=original['cases'][workload][pol+'/'+mode]['profile']
    for k in ['malloc_calls','pointer_inc','pointer_dec','object_reset_unique','object_reset_shared','signal_reset_unique','signal_reset_shared','object_reused','signal_reused','builtin_object_reset_unique','builtin_object_reset_shared','builtin_object_reused']:
      assert dd[k]==ref['event_delta'][k],(ver,pol,workload,mode,k,dd[k],ref['event_delta'][k])
    assert j['digest']==ref['digest']
    assert j['teardown']['signals']==0
    assert j['teardown']['profile']['counts']['malloc_calls']==j['teardown']['profile']['counts']['free_calls']
    a,b={},{}
    for r in csv.reader((d/f'{dest}-{g}.csv').open()):
      if r[0]=='setup':a[r[1]]=list(map(int,r[2:]))
      if r[0]=='events':b[r[1]]=list(map(int,r[2:]))
    s={}; totals=[0]*len(names)
    for i,site in sites.items():
      delta=[x-y for x,y in zip(b.get(i,[0]*len(names)),a.get(i,[0]*len(names)))]
      w.writerow([ver,pol,mode,workload,i,site['function'],site['operation'],site['code'],*delta])
      totals=[x+y for x,y in zip(totals,delta)]
      if delta[0] and not site['operation'].startswith('reset'):
        key=(site['function'],site['code'].split(' = ')[0]);assert key not in s,key
        s[key]=delta[4]
    # Every emitted reset/reuse, including signal-reset dispatch and destination alternatives.
    assert totals[1]==dd['object_reset_unique']-dd['builtin_object_reset_unique']+dd['signal_reset_unique']
    assert totals[2]==dd['object_reset_shared']-dd['builtin_object_reset_shared']+dd['signal_reset_shared']
    assert totals[3]==dd['object_reused']-dd['builtin_object_reused']+dd['signal_reused']
    results.append((s,dd['malloc_calls']))
   es,et=results[0];gs,gt=results[1]
   diffs={key:gs.get(key,0)-es.get(key,0) for key in es.keys()|gs.keys() if gs.get(key,0)!=es.get(key,0)}
   assert diffs=={('rizz_dashboard_take','rz_box_t rizz_var483'):gt-et}
   print(ver,mode,workload,et,gt,gt-et)
