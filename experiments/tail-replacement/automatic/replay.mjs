// Run with the archived workbook, actual host and production engine wrappers.
import assert from 'node:assert/strict';
import {createHash} from 'node:crypto';
import {readFile} from 'node:fs/promises';
import {dirname,join} from 'node:path';
import {fileURLToPath,pathToFileURL} from 'node:url';
import {createWorkbook} from './src/spreadsheet/store.js';
import {createJsEngine} from './src/spreadsheet/js-engine.js';
import {createWasmEngine} from './src/spreadsheet/wasm-engine.js';
import {createOracle,makeTrace,REPLAY_SEED,REPLAY_BATCH_COUNTS,WIDTH,SCENARIOS,SIZES,MAX_BATCH} from './src/spreadsheet/workbook.js';
const base=dirname(dirname(fileURLToPath(import.meta.url)));
const meta=JSON.parse(await readFile(join(base,'metadata.json')));
const visible=12;
const variants=['js',meta.profile];
const results={metadata:meta,seed:REPLAY_SEED,variants:{}};
const scalar=(wasm,fn,len)=>Array.from(new BigUint64Array(wasm.HEAP32.buffer,wasm[fn](),len),Number);
const delta=(a,b)=>a.map((v,i)=>v-b[i]);
const obj=(keys,a)=>Object.fromEntries(keys.map((k,i)=>[k,a[i]]));
const hashWords=(hash,a)=>hash.update(Buffer.from(Int32Array.from(a).buffer));
for(const mode of variants){
  let wasm;
  if (mode!=='js'){
    const entry=join(base,mode,'spreadsheet-counted');
    const {default:createModule}=await import(pathToFileURL(entry+'.mjs'));
    wasm=await createModule({wasmBinary:await readFile(entry+'.wasm')});
    const [scheduler, flags] = {'lean-scan':[0,1],'lean-ready':[4,11],'lean-delta':[3,9]}[mode];
    assert.equal(wasm._sheet_scheduler_mode(),scheduler);
    assert.equal(wasm._sheet_experiment_flags(),(flags & ~1) | meta.destination);
    assert.equal(wasm._sheet_profile_ho(),Number(scheduler===4 && meta.destination));
    assert.equal(wasm._sheet_profile_fusion(),meta.delay_fusion);
  }
  const scenarios={};
  for(const rows of SIZES) for(const scenario of SCENARIOS){
    const key = `${rows}/${scenario}`;
    const n=Object.keys(meta.locations).length+1;
    const rawCounters=()=>({
      metrics:scalar(wasm,'_sheet_profile_metrics',meta.metrics.length),
      hits:scalar(wasm,'_sheet_profile_hits',n),
      mallocs:scalar(wasm,'_sheet_profile_mallocs',n),
      bytes:scalar(wasm,'_sheet_profile_bytes',n),
    });
    const preSetup=wasm?rawCounters():null;
    const engine=wasm?createWasmEngine(wasm,rows):createJsEngine(rows,{instrument:true});
    const oracle=createOracle(rows);
    let effective;
    const app=createWorkbook({...engine,apply(batch){return effective=engine.apply(batch);}},rows,{start:0,count:visible});
    const notices=[];
    app.subscribe(words=>notices.push(Array.from(words)));
    const hash=createHash('sha256');
    let previous=Array.from(oracle.collect(0,visible));
    const full=()=>oracle.collect(0,rows);
    assert.deepEqual(engine.collect(0,rows),full());
    assert.deepEqual(Array.from(app.snapshot()),previous);
    hashWords(hash,full());
    const snapshot=()=>{
      const stats=engine.stats();
      if(!wasm)return {stats};
      return {
        stats,
        ...rawCounters(),
        destination:Array.from(new Int32Array(wasm.HEAP32.buffer,wasm._sheet_destination_stats_data(),2)),
        index:Array.from(new Int32Array(wasm.HEAP32.buffer,wasm._sheet_scheduler_stats_data(),7)),
      };
    };
    const before=snapshot(), batches=makeTrace(rows,scenario,REPLAY_BATCH_COUNTS[scenario],REPLAY_SEED);
    let effectiveTotal=0, actions=0;
    const touched=new Map(), initial=full();
    for(const batch of batches){
      for(const action of batch) touched.set(action[0]*rows+action[1], action);
      const expectedEffective=oracle.apply(batch);
      app.apply(batch);
      assert.equal(effective,expectedEffective);
      assert.deepEqual(engine.collect(0,rows),full());
      const next=Array.from(oracle.collect(0,visible));
      assert.deepEqual(Array.from(app.snapshot()),next);
      const changed=next.some((v,i)=>v!==previous[i]);
      assert.deepEqual(notices,changed?[next]:[]);
      notices.length=0;previous=next;
      effectiveTotal+=effective;actions+=batch.length;
      hashWords(hash,[batch.length,...batch.flat(),effective,Number(changed)]);
      hashWords(hash,full());
    }
    const after=snapshot();
    const d={};
    for(const key of Object.keys(before.stats))d[key]=after.stats[key]-before.stats[key];
    const record={batches:batches.length,actions,effective:effectiveTotal,sha256:hash.digest('hex'),statsDelta:d};
    if(wasm){
      record.setup={
        metrics:obj(meta.metrics,delta(before.metrics,preSetup.metrics)),
        hits:delta(before.hits,preSetup.hits),
        mallocs:delta(before.mallocs,preSetup.mallocs),
        bytes:delta(before.bytes,preSetup.bytes),
      };
      record.setup.metrics.rc_mutations=record.setup.metrics.pointer_inc+record.setup.metrics.pointer_dec+record.setup.metrics.parent_zero_writes;
      assert.equal(record.setup.mallocs.reduce((s,v)=>s+v,0),record.setup.metrics.malloc_calls);
      assert.equal(record.setup.bytes.reduce((s,v)=>s+v,0),record.setup.metrics.malloc_requested_bytes);
      record.metrics=obj(meta.metrics,delta(after.metrics,before.metrics));
      record.metrics.rc_mutations=record.metrics.pointer_inc+record.metrics.pointer_dec+record.metrics.parent_zero_writes;
      record.liveRequestedBytes={before:before.metrics[meta.metrics.indexOf('live_requested_bytes')],after:after.metrics[meta.metrics.indexOf('live_requested_bytes')]};
      record.destination=obj(['attempts','hits'],delta(after.destination,before.destination));
      record.indexDelta=obj(['edge_links','edge_unlinks','enqueues','fallbacks','relabels','live_edges','index_bytes'],delta(after.index,before.index));
      record.extra=Object.fromEntries(Object.entries(meta.extra).map(([name,i])=>[name,after.hits[i]-before.hits[i]]));
      record.sites={};
      for(let i=1;i<after.hits.length;i++){
        const counts=[after.hits[i]-before.hits[i],after.mallocs[i]-before.mallocs[i],after.bytes[i]-before.bytes[i]];
        if(counts.some(Boolean))record.sites[i]=obj(['hits','mallocs','bytes'],counts);
      }
      assert.equal(Object.values(record.sites).reduce((s,c)=>s+c.mallocs,0),record.metrics.malloc_calls);
      assert.equal(Object.values(record.sites).reduce((s,c)=>s+c.bytes,0),record.metrics.malloc_requested_bytes);
    }
    // Reset using the original values, and verify every full workbook and
    // effective action count. The event counters above exclude reset.
    const resets=[];
    for(const [kind,row,value] of touched.values()){
      const original=kind===0 ? row%31 : kind===1 ? -(row%17) : 0;
      if(value!==original)resets.push([kind,row,original]);
    }
    record.resetBatches=0;
    for(let i=0;i<resets.length;i+=MAX_BATCH){
      const batch=resets.slice(i,i+MAX_BATCH);
      const expectedEffective=oracle.apply(batch);
      app.apply(batch);
      assert.equal(effective,expectedEffective);
      assert.deepEqual(engine.collect(0,rows),full());
      const next=Array.from(oracle.collect(0,visible));
      assert.deepEqual(Array.from(app.snapshot()),next);
      assert.deepEqual(notices,next.some((v,j)=>v!==previous[j])?[next]:[]);
      notices.length=0;
      previous=next;
      record.resetBatches++;
    }
    assert.deepEqual(full(),initial);
    assert.deepEqual(engine.collect(0,rows),initial);
    app.dispose();
    const disposed=snapshot();
    assert.equal(disposed.stats.liveNodes,0);
    assert.equal(disposed.stats.attachments,0);
    if(wasm)assert.equal(disposed.index[5],0);
    record.disposed={liveNodes:disposed.stats.liveNodes,attachments:disposed.stats.attachments,liveEdges:wasm?disposed.index[5]:disposed.stats.liveEdges,
      liveRequestedBytes:wasm?disposed.metrics[meta.metrics.indexOf('live_requested_bytes')]:undefined};
    if(mode!=='js')assert.equal(record.sha256,results.variants.js[key].sha256);
    scenarios[key]=record;
  }
  results.variants[mode]=scenarios;
}
console.log(JSON.stringify(results,null,2));
