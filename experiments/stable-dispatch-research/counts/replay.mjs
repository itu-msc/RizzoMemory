// Count-only replay. The original workbook oracle is independent of the compiler.
import assert from 'node:assert/strict';
import {spawnSync} from 'node:child_process';
import {createHash} from 'node:crypto';
import {readFileSync} from 'node:fs';
import {join} from 'node:path';
import {pathToFileURL} from 'node:url';
const [scratch, archive] = process.argv.slice(2);
const web = join(scratch,'web/src/spreadsheet');
const {createOracle, makeTrace, SIZES, SCENARIOS, REPLAY_BATCH_COUNTS, REPLAY_SEED, WIDTH, MAX_BATCH} =
  await import(pathToFileURL(join(web,'workbook.js')));
const {createWasmEngine} = await import(pathToFileURL(join(web,'wasm-engine.js')));
const {createWorkbook} = await import(pathToFileURL(join(web,'store.js')));
const fields = JSON.parse(readFileSync(join(scratch,'fields.json')));
const prior = JSON.parse(readFileSync(join(archive,'node-verification.json'))).counted;
const manifest = JSON.parse(readFileSync(join(scratch,'manifest.json')));
const counters = v => Object.fromEntries(fields.map((f,i)=>[f,v[i]]));
const diff = (b,a) => Object.fromEntries(fields.map(f=>[f,a[f]-b[f]]));
const hashWords = (h,words)=>h.update(Buffer.from(Int32Array.from(words).buffer));
const signature = v => Object.fromEntries(Object.entries(v).filter(([k])=>!k.includes('bytes')));
const outputs = {};
function resetBatches(rows,batches) {
  const touched = new Map();
  for(const batch of batches) for(const action of batch) touched.set(action[0]*rows+action[1],action);
  const edits=[];
  for (const [kind,row,final] of touched.values()){
    const original=kind===0?row%31:kind===1?-(row%17):0;
    if(final!==original) edits.push([kind,row,original]);
  }
  const resets=[];
  for(let i=0;i<edits.length;i+=MAX_BATCH)resets.push(edits.slice(i,i+MAX_BATCH));
  return resets;
}
for (const [mode,expectedMode,flags,priorMode] of [['ready4',4,11,'ready-f1-b'],['delta',3,9,null],['scan',0,1,'scan-f1-b']]) {
  const inst=(await import(pathToFileURL(join(scratch,mode+'.mjs')))).default;
  const wasm=await inst({wasmBinary:readFileSync(join(scratch,mode+'.wasm'))});
  assert.equal(wasm._sheet_scheduler_mode(),expectedMode);
  assert.equal(wasm._sheet_experiment_flags(),flags);
  assert.equal(createHash('sha256').update(readFileSync(join(scratch,mode+'.wasm'))).digest('hex'),manifest.artifacts[mode][mode+'.wasm']);
  const get=()=>counters(new Int32Array(wasm.HEAP32.buffer,wasm._count_data()>>>0,fields.length));
  const hash=createHash('sha256');
  const records={};
  let events=0,lifetimes=0,resetEvents=0;
  for(const rows of SIZES)for(const scenario of SCENARIOS)for(const individual of [false,true]){
    const trace=makeTrace(rows,scenario,REPLAY_BATCH_COUNTS[scenario],REPLAY_SEED);
    const batches=trace.flatMap(batch=>individual?batch.map(a=>[a]):[batch]);
    const resets=resetBatches(rows,trace);
    const p=spawnSync(join(scratch,mode),[],{input:rows+'\n'+[...batches,...resets].map(b=>[b.length,...b.flat()].join(' ')).join('\n')+'\n',maxBuffer:100*1024*1024});
    assert.equal(p.status,0,p.stderr.toString());
    const words=new Int32Array(p.stdout.buffer,p.stdout.byteOffset,p.stdout.length/4);
    let cursor=0;
    function readNative(rows){
      const effective=words[cursor++];
      const stats=counters(words.subarray(cursor,cursor+fields.length));cursor+=fields.length;
      const cells=words.subarray(cursor,cursor+rows*WIDTH);cursor+=rows*WIDTH;
      return {effective,stats,cells};
    }
    const engine=createWasmEngine(wasm,rows),oracle=createOracle(rows);
    const app=createWorkbook(engine,rows,{start:0,count:12});
    let actualEffective;
    const apply=engine.apply;engine.apply=b=>(actualEffective=apply(b));
    let notices=[];app.subscribe(v=>notices.push(Array.from(v)));
    let previous=Array.from(oracle.collect(0,12));
    const initial=get(), nativeInitial=readNative(rows);
    // Native is a fresh process; Wasm retains cumulative runtime stats across lifetimes.
    assert.deepEqual(nativeInitial.cells,oracle.collect(0,rows));
    assert.deepEqual(engine.collect(0,rows),oracle.collect(0,rows));
    assert.deepEqual(Array.from(app.snapshot()),previous);
    hash.update(`${rows}/${scenario}/${individual}\n`);
    hashWords(hash,oracle.collect(0,rows));
    let last=initial,nlast=nativeInitial.stats;
    const perEvent=[];
    for(const [i,batch] of [...batches,...resets].entries()){
      const effective=oracle.apply(batch);app.apply(batch);
      const expected=oracle.collect(0,rows);
      const native=readNative(rows);
      assert.equal(actualEffective,effective);
      assert.equal(native.effective,effective);
      assert.deepEqual(native.cells,expected);
      assert.deepEqual(engine.collect(0,rows),expected);
      const next=Array.from(expected.subarray(0,12*WIDTH));
      assert.deepEqual(Array.from(app.snapshot()),next);
      const changed=next.some((w,j)=>w!==previous[j]);
      assert.deepEqual(notices,changed?[next]:[]);
      notices=[];previous=next;
      const after=get(),delta=diff(last,after);
      const nativeDelta=diff(nlast,native.stats);
      try {assert.deepEqual(signature(nativeDelta),signature(delta));}
      catch(e){console.error(mode,rows,scenario,individual,i,batch);throw e;}
      assert.equal(delta.visits,delta.scan_visits+delta.candidate_visits);
      assert.equal(delta.root_tick_checks,delta.visits);
      assert.equal(delta.root_tick_checks,delta.root_tick_accepts+delta.root_tick_rejects);
      assert.equal(delta.tick_nodes,['never','app','wait','watch','tail','sync'].reduce((s,k)=>s+delta['tick_'+k],0));
      if(expectedMode!==0)assert.equal(delta.root_tick_rejects,0);
      assert.equal(delta.fallbacks,0);
      if(i<batches.length){
        events++;
        hashWords(hash,[batch.length,...batch.flat(),effective,Number(changed)]);
        hashWords(hash,expected);
        perEvent.push({batch,effective,published:Number(changed),wasm:delta,native:nativeDelta});
        if(priorMode&&!individual){
          const priorBatch=prior[priorMode].counts.find(c=>c.rows===rows&&c.scenario===scenario).batches[i];
          const expectedFields={effective,published:Number(changed),steps:delta.steps,scannedNodes:delta.visits,
            derivedComputations:['L','R','J','S','D','C'].reduce((s,k)=>s+delta['formula_'+k],0),
            leftComputations:delta.formula_L,rightComputations:delta.formula_R,diamondComputations:delta.formula_J,
            selectedComputations:delta.formula_S,denseComputations:delta.formula_D,childComputations:delta.formula_C};
          for(const [k,v] of Object.entries(expectedFields))assert.equal(v,priorBatch[k],mode+'/'+rows+'/'+scenario+'/'+k);
        }
      }else resetEvents++;
      last=after;nlast=native.stats;
    }
    assert.deepEqual(engine.collect(0,rows),createOracle(rows).collect(0,rows));
    app.dispose();const disposed=get();const nd=readNative(0).stats;
    assert.equal(cursor,words.length);
    for(const d of [disposed,nd])for(const k of ['workbook_nodes','workbook_attachments','live_edges','block_count'])assert.equal(d[k],0);
    records[`${rows}/${scenario}/${individual?'individual':'batch'}`]={initial,nativeInitial:nativeInitial.stats,perEvent,
      totals:Object.fromEntries(fields.map(f=>[f,perEvent.reduce((sum,e)=>sum+e.wasm[f],0)])),
      disposed:signature(disposed),nativeDisposed:signature(nd)};
    lifetimes++;
  }
  const sha=hash.digest('hex');
  assert.equal(sha,'99fa33874cf9ddde78163a3a9307440a211368dc6666ea4d5f4fc7ee64e01f3e');
  assert.equal(events,970);assert.equal(lifetimes,20);
  outputs[mode]={sha,events,lifetimes,resetEvents,records};
  console.error(mode,'verified',events,lifetimes,resetEvents,sha);
}
console.log(JSON.stringify({fields,outputs}));
