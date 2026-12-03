import assert from "node:assert/strict";
import {readFile} from "node:fs/promises";
import {join} from "node:path";
const root="/tmp/rizzo-tail-automatic.MVgMNq";
const {createOracle, makeTrace, REPLAY_BATCH_COUNTS, REPLAY_SEED, MAX_BATCH} = await import(join(root,"lean-ready/web/src/spreadsheet/workbook.js"));
const {createWasmEngine}=await import(join(root,"lean-ready/web/src/spreadsheet/wasm-engine.js"));
const modes=["ready-f1-t0","ready-f1-t1","scan-f1-t0","scan-f1-t1","ready-f0-t0","ready-f0-t1"];
const scenarios=["dense","sparse","switch","churn","diamond"];
const output=[];
for (const mode of modes) {
 const folder=join(root,"profile-"+mode);
 const meta=JSON.parse(await readFile(join(folder,"metadata.json")));
 const modulePath=join(folder,meta.profile,"spreadsheet-counted");
 const {default:createModule}=await import(modulePath+".mjs");
 const wasmBinary=await readFile(modulePath+".wasm");
 const factory=()=>createModule({wasmBinary});
 const snap=wasm=>{
   const buf=wasm.HEAP32.buffer;
   const metric=Array.from(new BigUint64Array(buf,wasm._sheet_profile_metrics(),meta.metrics.length),Number);
   const hit=meta.extra.tail_replacement_hits;
   return {capacity:buf.byteLength,allocationCalls:metric[0],bytes:metric[1],live:metric[7],peak:metric[8],hits:hit==null?0:Number(new BigUint64Array(buf,wasm._sheet_profile_hits(),hit+1)[hit])};
 };
 for(const fresh of [true,false]){
  let wasm=await factory();
  for(const rows of [128,1280]) for(const scenario of scenarios){
   if(fresh) wasm=await factory();
   const before=snap(wasm), engine=createWasmEngine(wasm,rows), oracle=createOracle(rows), setup=snap(wasm);
   const trace=makeTrace(rows,scenario,REPLAY_BATCH_COUNTS[scenario],REPLAY_SEED);
   const touched=new Map();
   for(const batch of trace) for(const action of batch) touched.set(action[0]*rows+action[1],action);
   const edits=[];
   for(const [kind,row,final] of touched.values()){
    const original=kind===0?row%31:kind===1?-(row%17):0;
    if(final!==original) edits.push([kind,row,original]);
   }
   const reset=[];
   for(let i=0;i<edits.length;i+=MAX_BATCH)reset.push(edits.slice(i,i+MAX_BATCH));
   const check=()=>assert.deepEqual(engine.collect(0,rows),oracle.collect(0,rows));
   const apply=batches=>{for(const batch of batches){assert.equal(engine.apply(batch),oracle.apply(batch));check();}};
   check();
   const phases=[];
   for(let i=0;i<24;i++){
    const r0=snap(wasm);apply(reset);const r1=snap(wasm);
    apply(trace);const t1=snap(wasm);
    phases.push({i,resetHits:r1.hits-r0.hits,traceHits:t1.hits-r1.hits,resetAllocationCalls:r1.allocationCalls-r0.allocationCalls,traceAllocationCalls:t1.allocationCalls-r1.allocationCalls,capacity:t1.capacity,live:t1.live,peak:t1.peak});
   }
   engine.dispose();
   const disposed=snap(wasm);
   assert.equal(engine.stats().liveNodes,0);
   output.push({mode,fresh,rows,scenario,before,setup,phases,disposed});
   }
 }
}
console.log(JSON.stringify(output,null,2));
