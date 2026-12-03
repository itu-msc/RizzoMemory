import assert from "node:assert/strict";
import { readFileSync } from "node:fs";
import { join, dirname } from "node:path";
import { fileURLToPath } from "node:url";
import { Session } from "node:inspector";
import { createWorkbook } from "./js/store.js";
import { createWasmEngine } from "./js/wasm-engine.js";
const root = dirname(fileURLToPath(import.meta.url));
const [variant, fixture, mode, repsArg="1", samplesArg="1", intervalArg="100"] = process.argv.slice(2);
const verify = mode === "verify";
assert(verify || process.env.CONTINUATION_QUIET_WINDOW === "confirmed");
const reps = Number(repsArg), samples = Number(samplesArg), interval = Number(intervalArg);
const buf = readFileSync(fixture);
let pos = 0;
const next = () => { const x=buf.readInt32LE(pos); pos+=4; return x; };
const rows=next(), num=next(), cells=()=>Array.from({length:rows*8},next);
const initial=cells();
function readBatches(n) {
  return Array.from({length:n},()=> {
    const count=next(), effective=next();
    return {batch:Array.from({length:count},()=>[next(),next(),next()]),effective,expected:cells()};
  });
}
const trace=readBatches(num), reset=readBatches(next());
assert.equal(pos,buf.length);
let engine, counts;
if (variant.startsWith("js")) {
  const mod=await import(variant==="js-counted"?"./js/counted.js":"./js/js-engine.js");
  engine=mod.createJsEngine(rows);
  counts=mod.phaseCounts;
} else {
  const name=variant==="wasm-named"?"named":variant==="wasm-optimized"?"optimized":"spreadsheet";
  const {default: factory}=await import("./"+name+".mjs");
  const wasm=await factory({wasmBinary:readFileSync(join(root,name+".wasm"))});
  assert.equal(wasm._sheet_scheduler_mode(),4);
  assert.equal(wasm._sheet_experiment_flags(),11);
  engine=createWasmEngine(wasm,rows);
}
const sum=(x)=>x.reduce((a,b)=>a+b,0);
let active=false, elapsed=0, recent;
const apply = engine.applyPrepared ? engine.applyPrepared : engine.apply;
// This named frame isolates core from prepare, publish, collection, reset.
function coreApply(prepared) {
  const start=verify?0:performance.now();
  const result=apply(prepared);
  if(!verify) elapsed+=performance.now()-start;
  return result;
}
const wrapped={...engine,apply(batch) {
  const prepared=engine.prepare?engine.prepare(batch):batch;
  recent=active?coreApply(prepared):apply(prepared);
  return recent;
}};
const workbook=createWorkbook(wrapped,rows);
function check(expected) {
  assert.deepEqual(Array.from(engine.collect(0,rows)),expected);
  assert.deepEqual(Array.from(workbook.snapshot()),expected.slice(0,Math.min(rows,12)*8));
}
function replay(batches,checking) {
  for(const b of batches) {
    workbook.apply(b.batch);
    assert.equal(recent,b.effective);
    if(checking) check(b.expected);
  }
}
function one(checking=false) {
  active=true; replay(trace,false); active=false;
  if(checking) check(trace.at(-1).expected);
  replay(reset,false);
  if(checking) check(initial);
}
check(initial);
if(verify) {
  if(counts) for(const k in counts) counts[k]=0;
  active=true; replay(trace,true); active=false;
  const saved=counts?{...counts}:undefined;
  replay(reset,true); check(initial); workbook.dispose();
  assert.equal(engine.stats().liveNodes,0);
  console.log(JSON.stringify({verifiedBatches:trace.length,verifiedResetBatches:reset.length,counts:saved,disposed:true}));
} else {
  assert(variant!=="js-counted");
  for(let i=0;i<5;i++) one();
  const results=[];
  const session=new Session();
  const post=(method,params={})=>new Promise((resolve,reject)=>session.post(method,params,(err,res)=>err?reject(err):resolve(res)));
  if(mode==="profile"){session.connect();await post("Profiler.enable");await post("Profiler.setSamplingInterval",{interval});}
  for(let i=0;i<samples;i++){
    elapsed=0;
    if(mode==="profile") await post("Profiler.start");
    for(let j=0;j<reps;j++) one(j===reps-1);
    const record={coreNs:Math.round(elapsed*1e6)};
    if(mode==="profile"){
      const {profile}=await post("Profiler.stop");
      const nodes=new Map(profile.nodes.map(x=>[x.id,x]));
      const parents=new Map();
      for(const n of profile.nodes) for(const c of n.children??[]) parents.set(c,n.id);
      const categories=variant.startsWith("wasm")?{
        queue:/rz_heap_(seed|block_(enqueue|pop|before|insert|remove|clear|dequeue))/,
        notification:/rz_heap_notify/,dispatch:/rz_heap_advance_current|set_attachment/,
        formula:/rizz_sheet_(left|right|diamond|selected|dependent|child)_value$/,
        refresh:/rz_heap_delta_update/
      }:{formula:/^formulaValue$/,notification:/^enqueueDependents$/,bookkeeping:/^(recompute|storeValue|propagate|applyAction|addEdge|removeEdge)$/};
      const hits={}, functions={};
      let totalHits=0, outsideHits=0;
      for(const id of profile.samples??[]){
        let cur=id, category, inside=false, leaf=nodes.get(id).callFrame.functionName;
        while(cur!==undefined){
          const name=nodes.get(cur).callFrame.functionName;
          if(name==="coreApply"){inside=true;break;}
          if(!category) for(const [label,re] of Object.entries(categories)) if(re.test(name)){category=label;break;}
          cur=parents.get(cur);
        }
        if(!inside){outsideHits++;continue;}
        category??="other";
        hits[category]=(hits[category]??0)+1;
        functions[leaf]=(functions[leaf]??0)+1;
        totalHits++;
      }
      Object.assign(record,{hits,totalHits,outsideHits,functions});
    }
    results.push(record);
  }
  if(mode==="profile")session.disconnect();
  workbook.dispose();
  assert.equal(engine.stats().liveNodes,0);
  console.log(JSON.stringify({samples:results,disposed:true}));
}
