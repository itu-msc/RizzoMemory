#!/usr/bin/env python3
"""Replay block membership/masks, verify pop order and counted work."""
import collections as C
import gzip,json,sys
from pathlib import Path
d=Path(sys.argv[1]) if len(sys.argv)>1 else Path(__file__).resolve().parent
raw=json.loads(gzip.decompress((d/'counts.json.gz').read_bytes()))['summary']
keys='order_steps tree_steps block_activations block_deactivations block_splits block_merges block_redistributions block_moves'.split()
def analyze(path):
    name=path.name.removesuffix('.trace.gz')
    data=raw[name]; nodes={}; ids=[]; root=0; snap=None
    batch=-1; initial=None; last=None; e=None; events=[]; totals=C.Counter(); batch_counts=None; contract=C.Counter(); popped=None; seeding=False
    def depth(b):
        result=0
        while nodes[b][2]:
            b=nodes[b][2]; result+=1
        return result
    def walk(b):
        while b:
            yield b
            b=nodes[b][2]
    for line in gzip.open(path,'rt'):
        parts=line.split()
        tag=parts[0]; args=parts[1:]
        if tag=='S':
            root=int(args[0]); snap={}
        elif tag=='N':
            b,n,r,p,l,q,f=int(args[0]),int(args[1]),int(args[2],16),*map(int,args[3:])
            snap[b]=[n,r,p,l,q,f]
        elif tag=='Z':
            if initial is None:
                initial={'blocks':len(snap),'root':root,'occupancy':dict(C.Counter(v[0] for v in snap.values())),
                    'height':0}
            # Preserve the snapshot order; validate parent links and in-order traversal.
            def inorder(b,parent=0):
                if not b:return []
                n,r,p,l,q,f=snap[b]
                assert p==parent,(name,b,p,parent)
                assert r>>n==0
                result=inorder(l,b)+[b]+inorder(q,b)
                assert f==next((x for x in result if snap[x][1]),0),(name,b,f)
                return result
            assert inorder(root)==list(snap)
            if nodes:
                for b,v in snap.items():
                    assert nodes[b][:2]==v[:2],(name,b,nodes[b],v)
            nodes=snap;ids=list(snap);snap=None
            if initial['height']==0:initial['height']=1+max(map(depth,ids))
        elif tag=='K':
            last=list(map(int,args))
        elif tag=='B':
            batch+=1; batch_counts=last[:]; contract.clear()
            assert int(args[0])==len(data['records'][batch]['batch'])
        elif tag=='U':
            i,code,row,value=map(int,args)
            assert [code,row,value]==data['records'][batch]['batch'][i]
        elif tag=='H':
            assert e is None
            e={'batch':batch,'update':int(args[0]),'counts':C.Counter(),'activations':[],'deactivations':[],
                'pops':[],'maskAtFirstDependentPop':None,'activationUnion':set(),'deactivationUnion':set(),
                'readyStepsByCause':C.Counter(),'comparisonsByType':C.Counter()}
            cause=None; seeding=True; popped=None
        elif tag in ('E','C'):
            b,slot=int(args[0]),int(args[1]); old,new=map(lambda x:int(x,16),args[2:])
            assert nodes[b][1]==old and slot<nodes[b][0]
            assert new==(old|(1<<slot) if tag=='E' else old&~(1<<slot))
            nodes[b][1]=new
            if tag=="E" and seeding: contract["seed_attempts"]+=1
            if e:
                e['counts'][tag]+=1
                if old==0 or new==0:
                    kind='activations' if old==0 else 'deactivations'
                    e[kind].append(b)
                    e['counts'][kind]+=1
                    e['activationUnion' if old==0 else 'deactivationUnion'].update(walk(b))
                    cause=kind
        elif tag=='P':
            b,slot=map(int,args)
            seeding=False; popped=(b,slot); contract["pops"]+=1
            if (b,slot)==(ids[0],0):contract["first_indexed_pops"]+=1
            assert b==next(x for x in ids if nodes[x][1]),(name,b)
            mask=nodes[b][1]
            assert slot==(mask&-mask).bit_length()-1
            assert nodes[root][5]==b
            if e:
                if len(e['pops'])==1:
                    e['maskAtFirstDependentPop']={str(x):f'{nodes[x][1]:08x}' for x in ids if nodes[x][1]}
                e['pops'].append([b,slot])
        elif tag=='R':
            b,old,new=map(int,args)
            n,r,p,l,q,f=nodes[b]
            assert old==f
            expected=(nodes[l][5] if l else 0) or (b if r else 0) or (nodes[q][5] if q else 0)
            assert new==expected,(name,line,expected)
            nodes[b][5]=new
            contract["tree_steps"]+=1
            if e:
                e['counts']['R']+=1
                e['readyStepsByCause'][cause or 'structural']+=1
        elif tag=='O':
            a,sa,b,sb=map(int,args)
            assert a in nodes and b in nodes
            assert (a,sa)==popped and not seeding
            contract["edges"]+=1
            if (a,sa)==(ids[0],0):contract["first_indexed_edges"]+=1
            if e:
                typ='same' if a==b else 'adjacent' if abs(ids.index(a)-ids.index(b))==1 else 'rank'
                e['comparisonsByType'][typ]+=1
                e['counts']['order']+=1+(depth(a)+depth(b) if typ=='rank' else 0)
        elif tag=='T':
            b,p,l,q,f=map(int,args)
            nodes[b][2:]=[p,l,q,f]
            contract["tree_steps"]+=1
            if e:e['counts']['T']+=1
        elif tag=='A':
            b=int(args[0]);nodes[b]=[0,0,0,0,0,0]
            if e:e['counts']['A']+=1
        elif tag=='F':
            b=int(args[0]);del nodes[b]
            if e:e['counts']['F']+=1
        elif tag in ('I','D'):
            b,slot,n=int(args[0]),int(args[1]),int(args[2]); mask=int(args[3],16)
            oldn,old=nodes[b][:2]; low=(1<<slot)-1
            expected=(old&low)|(((old&~low)<<1) if tag=='I' else ((old>>1)&~low))
            assert n==oldn+(1 if tag=='I' else -1) and mask==expected
            contract["block_moves"]+=(oldn-slot if tag=="I" else n-slot)
            nodes[b][:2]=[n,mask];cause='structural'
            if e:e['counts'][tag]+=1
        elif tag=='M':
            a,b,na,ra,nb,rb=int(args[0]),int(args[1]),int(args[2]),int(args[3],16),int(args[4]),int(args[5],16)
            oa,ma=nodes[a][:2];ob,mb=nodes[b][:2]
            assert na+nb==oa+ob and (ra|(rb<<na))==(ma|(mb<<oa))
            contract["block_moves"]+=(nb if na<oa else na-oa+nb)
            nodes[a][:2]=[na,ra];nodes[b][:2]=[nb,rb];cause='structural'
            if e:e['counts']['M']+=1
        elif tag=='X':
            b=int(args[0]);assert nodes[b][1]==int(args[1],16);nodes[b][1]=0
            cause='structural'
        elif tag=='J':
            # J is absolute; actions between heap updates can also mutate topology.
            current=list(map(int,args))
            e['absolute']=dict(zip(keys,current))
            for k in ('activationUnion','deactivationUnion'):e[k]=len(e[k])
            assert not any(v[1] for v in nodes.values()),name
            events.append(e);e=None
        elif tag=='V':
            assert int(args[0]) in (0,1)
        elif tag=='Q':
            current=list(map(int,args))
            for k,a,b in zip(keys,batch_counts,current):
                assert b-a==data['records'][batch]['delta'][k],(name,batch,k,b-a,data['records'][batch]['delta'][k])
            delta=data['records'][batch]['delta']
            assert contract['edges']==delta['notify_order_tests']==delta['notify_mask_tests']==delta['dependent_edge_visits']
            assert delta['notify_watch_tests']==delta['notify_order_rejects']==delta['root_tick_rejects']==delta['fallbacks']==0
            assert contract['seed_attempts']+contract['edges']==delta['enqueue_attempts']
            assert contract['first_indexed_edges']==delta['notify_first_source_edges']
            assert contract['first_indexed_pops']==delta['notify_first_source']
            assert contract['pops']==delta['notify_calls']==delta['candidate_visits']==delta['root_tick_accepts']
            assert contract['tree_steps']==delta['tree_steps']
            assert contract['block_moves']==delta['block_moves']
            last=current
        else:raise ValueError(tag)
    replay=[e for e in events if e['batch']<data['batches']]
    for e in replay:totals.update(e['counts'])
    for count,stat in [('order','order_steps'),('activations','block_activations'),('deactivations','block_deactivations')]:
        assert totals[count]==data['totals'][stat],(name,count,totals[count],data['totals'][stat])
    # Structural refresh can also occur outside heap updates during attachment actions.
    assert totals['R']+totals['T']<=data['totals']['tree_steps']
    if name.endswith('dense'):
        assert totals['R']+totals['T']==data['totals']['tree_steps']
        representative=replay[0]
        for e in replay[1:]:
            for k in ('counts','activations','deactivations','pops','maskAtFirstDependentPop','activationUnion','deactivationUnion','readyStepsByCause','comparisonsByType'):
                assert e[k]==representative[k],(name,k)
    else:representative=None
    return {'initial':initial,'updates':len(replay),'replayTotals':totals,'representativeDenseUpdate':representative,
            'eventCounts':[{'batch':e['batch'],'update':e['update'],'counts':e['counts'],'readyStepsByCause':e['readyStepsByCause'],
                            'activationUnion':e['activationUnion'],'deactivationUnion':e['deactivationUnion']} for e in replay]}
result={}
for p in sorted(d.glob('*.trace.gz')):
    result[p.name.removesuffix('.trace.gz')]=analyze(p)
    row=result[p.name.removesuffix('.trace.gz')]
    rep=row['representativeDenseUpdate']
    print(p.name,row['initial'],row['updates'],row['replayTotals'])
    if rep: print('one dense update',rep['counts'],rep['readyStepsByCause'],rep['comparisonsByType'],rep['activationUnion'],rep['deactivationUnion'])
(d/'analysis.json.gz').write_bytes(gzip.compress(json.dumps(result,separators=(',',':')).encode(),mtime=0))
