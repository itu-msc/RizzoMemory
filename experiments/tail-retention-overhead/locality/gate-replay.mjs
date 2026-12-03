// Production timing and separate untimed verification for one same-binary gate.
import assert from 'node:assert/strict';
import { createHash } from 'node:crypto';
import { readFile, writeFile } from 'node:fs/promises';
import { join, resolve } from 'node:path';
const [command, source, built, output, lifecycle, orderName='forward', samplesArg='21'] = process.argv.slice(2);
const archive=resolve(source), scratch=resolve(built);
assert.ok(['verify','time'].includes(command));
if(command==='time') {
  assert.equal(process.env.CONTINUATION_QUIET_WINDOW,'confirmed');
  assert.ok(['fresh','reused'].includes(lifecycle));
  assert.ok(['forward','reverse'].includes(orderName));
}
const warm=Number(samplesArg);
assert.ok(Number.isSafeInteger(warm)&&warm>=1&&warm<=101);
const {createOracle,makeTrace,REPLAY_BATCH_COUNTS,REPLAY_SEED,MAX_BATCH,SIZES}=await import(join(archive,'lean-ready/web/src/spreadsheet/workbook.js'));
const {createWorkbook}=await import(join(archive,'lean-ready/web/src/spreadsheet/store.js'));
const {createWasmEngine}=await import(join(archive,'lean-ready/web/src/spreadsheet/wasm-engine.js'));
const sha=bytes=>createHash('sha256').update(bytes).digest('hex');
const manifest=JSON.parse(await readFile(join(scratch,'manifest.json')));
assert.equal(manifest.sourceArchive,archive);
const modes=['tail-off','gate-off','gate-on'];
const scenarios=['dense','sparse','switch','churn','diamond'];
const plans=[];
for(const rows of SIZES) for(const scenario of scenarios) {
 const trace=makeTrace(rows,scenario,REPLAY_BATCH_COUNTS[scenario],REPLAY_SEED);
 const touched=new Map();
 for(const batch of trace) for(const action of batch) touched.set(action[0]*rows+action[1],action);
 const edits=[];
 for(const [kind,row,final] of touched.values()) {
  const original=kind===0?row%31:kind===1?-(row%17):0;
  if(final!==original) edits.push([kind,row,original]);
 }
 const reset=[];
 for(let i=0;i<edits.length;i+=MAX_BATCH)reset.push(edits.slice(i,i+MAX_BATCH));
 const oracle=createOracle(rows);
 const initial=Array.from(oracle.collect(0,rows));
 for(const batch of trace) oracle.apply(batch);
 const final=Array.from(oracle.collect(0,rows));
 plans.push({rows,scenario,trace,reset,initial,final});
}
const traceSHA=sha(JSON.stringify(plans));
const variants = {};
for(const mode of modes) {
 const label=mode==='tail-off'?'tail-off':'gate';
 const dir=label==='gate'?join(scratch,'ready-f1-t1/web/src/generated'):join(archive,'ready-f1-t0/web/src/generated');
 variants[mode]={};
 for(const counted of [false,true]) {
  const entry=counted?'spreadsheet-counted':'spreadsheet';
  const path=join(dir,entry);
  const wasmBinary=await readFile(path+'.wasm');
  for(const ext of ['.wasm','.mjs']) assert.equal(sha(await readFile(path+ext)),manifest.artifacts[label][entry+ext]);
  const {default:createModule}=await import(path+'.mjs');
  variants[mode][counted]=async()=>{
   const wasm=await createModule({wasmBinary});
   assert.equal(wasm._sheet_scheduler_mode(),4);
   assert.equal(wasm._sheet_experiment_flags(),11);
   if(label==='gate') {
    assert.equal(typeof wasm._sheet_research_tail_gate,'function');
    wasm._sheet_research_tail_gate(Number(mode==='gate-on'));
   } else {
    assert.equal(wasm._sheet_research_tail_gate,undefined);
   }
   return wasm;
  };
 }
}
const entryOrder=orderName==='reverse'?[...modes].reverse():modes;
const rotate=(n)=>entryOrder.slice(n%entryOrder.length).concat(entryOrder.slice(0,n%entryOrder.length));
async function run(policy,counted,timed) {
 const factories=variants;
 const shared={};
 if(policy==='reused') for(const mode of entryOrder) shared[mode]=await factories[mode][counted]();
 const records=[];
 for(const [caseNo,plan] of plans.entries()) {
  const {rows,scenario,trace,reset,initial,final}=plan;
  const apps={};
  for(const mode of rotate(caseNo)) {
   const wasm=policy==='fresh'?await factories[mode][counted]():shared[mode];
   // Gate is never changed after module creation, even across reused lifetimes.
   const beforeSetup=wasm.HEAP32.buffer.byteLength;
   const engine=createWasmEngine(wasm,rows);
   const oracle=createOracle(rows);
   let effective;
   const observed={...engine,apply(batch){return effective=engine.apply(batch);}};
   const app=createWorkbook(timed?engine:observed,rows,{start:0,count:12});
   const notices=[];
   app.subscribe(timed?()=>{}:words=>notices.push(Array.from(words)));
   assert.deepEqual(Array.from(engine.collect(0,rows)),initial);
   assert.deepEqual(Array.from(app.snapshot()),initial.slice(0,96));
   apps[mode]={wasm,engine,app,oracle,notices,checked:()=>effective,previous:initial.slice(0,96),hash:createHash('sha256'),records:[],beforeSetup,afterSetup:wasm.HEAP32.buffer.byteLength};
  }
  const checkedApply=(state,batch)=>{
   const expected=state.oracle.apply(batch);
   state.app.apply(batch);
   assert.equal(state.checked(),expected);
   const full=Array.from(state.oracle.collect(0,rows));
   assert.deepEqual(Array.from(state.engine.collect(0,rows)),full);
   const next=full.slice(0,96);
   assert.deepEqual(Array.from(state.app.snapshot()),next);
   assert.deepEqual(state.notices,next.some((x,j)=>x!==state.previous[j])?[next]:[]);
   state.notices.length=0;state.previous=next;
   state.hash.update(Buffer.from(Int32Array.from([batch.length,...batch.flat(),expected,...full]).buffer));
  };
  const samples=timed?warm:21;
  for(let i=0;i<3+samples;i++) for(const mode of rotate(caseNo+i)) {
   const state=apps[mode], {app,wasm}=state;
   if(timed) {
    for(const batch of reset) app.apply(batch);
    assert.deepEqual(Array.from(app.snapshot()),initial.slice(0,96));
    const started=performance.now(), batches=[];
    for(const batch of trace) batches.push(app.measure(batch));
    const outer=performance.now()-started;
    assert.deepEqual(Array.from(app.snapshot()),final.slice(0,96));
    if(i>=3) {
     const sums={core:0,bridge:0,total:0};
     for(const batch of batches)for(const key of Object.keys(sums))sums[key]+=batch[key];
     state.records.push({...sums,outer,batches});
    }
   } else {
    for(const batch of reset) checkedApply(state,batch);
    assert.deepEqual(Array.from(state.engine.collect(0,rows)),initial);
    for(const batch of trace) checkedApply(state,batch);
    assert.deepEqual(Array.from(state.engine.collect(0,rows)),final);
    state.records.push({replay:i,resetBatches:reset.length,traceBatches:trace.length,capacity:wasm.HEAP32.buffer.byteLength});
   }
  }
  const result={rows,scenario,order:rotate(caseNo),modes:{}};
  for(const mode of modes) {
   const state=apps[mode];
   const finalCapacity=state.wasm.HEAP32.buffer.byteLength;
   if(timed) assert.deepEqual(Array.from(state.engine.collect(0,rows)),final);
   const liveNodes=counted?state.engine.stats().liveNodes:null;
   state.app.dispose();
   assert.equal(state.engine.stats().liveNodes,0);
   assert.equal(state.engine.stats().attachments,0);
   if(counted) assert.equal(new Int32Array(state.wasm.HEAP32.buffer,state.wasm._sheet_scheduler_stats_data(),7)[5],0);
   result.modes[mode]={records:state.records,beforeSetup:state.beforeSetup,afterSetup:state.afterSetup,finalCapacity,disposedCapacity:state.wasm.HEAP32.buffer.byteLength,liveNodes, ...(!timed&&{oracleDigest:state.hash.digest('hex')})};
  }
  if(!timed) assert.equal(new Set(Object.values(result.modes).map(v=>v.oracleDigest)).size,1);
  records.push(result);
 }
 return records;
}
const frontendHashes={};
for(const file of ['workbook.js','store.js','wasm-engine.js']) frontendHashes[file]=sha(await readFile(join(archive,'lean-ready/web/src/spreadsheet',file)));
const base={manifestSHA:sha(await readFile(join(scratch,'manifest.json'))),artifacts:manifest.artifacts,traceSHA,frontendHashes,seed:REPLAY_SEED,node:process.version,plans:plans.map(({initial,final,...p})=>p)};
if(command==='verify') {
 const reports={};
 for(const policy of ['fresh','reused']) for(const counted of [false,true]) reports[policy+'/'+counted]=await run(policy,counted,false);
 for(const [i,plan] of plans.entries()) {
  assert.equal(new Set(Object.values(reports).flatMap(r=>Object.values(r[i].modes).map(v=>v.oracleDigest))).size,1);
 }
 await writeFile(output,JSON.stringify({...base,reports},null,2)+'\n',{flag:'wx'});
} else {
 const verificationPath=join(scratch,'node-verification.json');
 const verificationBytes=await readFile(verificationPath);
 const verification=JSON.parse(verificationBytes);
 // JSON serializes the valid integer -0 as 0. Compare the same serialized trace domain.
 for(const key of ['manifestSHA','artifacts','traceSHA','frontendHashes','seed','plans'])assert.deepEqual(verification[key],JSON.parse(JSON.stringify(base[key])));
 const proof=verification.reports[lifecycle+'/false'];
 assert.equal(proof.length,plans.length);
 for(const [i,plan] of plans.entries()){
  assert.equal(proof[i].rows,plan.rows);assert.equal(proof[i].scenario,plan.scenario);
  for(const mode of modes)assert.equal(proof[i].modes[mode].records.length,24);
  assert.equal(new Set(modes.map(mode=>proof[i].modes[mode].oracleDigest)).size,1);
 }
 const records=await run(lifecycle,false,true);
 await writeFile(output,JSON.stringify({...base,lifecycle,order:orderName,warmSamples:warm,preconditionReplays:3,verificationSHA:sha(verificationBytes),records},null,2)+'\n',{flag:'wx'});
}
