// Same ordinary workbook replay and verification as allocations/replay.mjs.
import assert from 'node:assert/strict';
import {createHash} from 'node:crypto';
import {readFile} from 'node:fs/promises';
import {dirname,join} from 'node:path';
import {fileURLToPath,pathToFileURL} from 'node:url';
import {createWorkbook} from './src/spreadsheet/store.js';
import {createJsEngine} from './src/spreadsheet/js-engine.js';
import {createWasmEngine} from './src/spreadsheet/wasm-engine.js';
import {createOracle,makeTrace,REPLAY_SEED,REPLAY_BATCH_COUNTS} from './src/spreadsheet/workbook.js';
const base=dirname(dirname(fileURLToPath(import.meta.url)));
const {stages,width,groups}=JSON.parse(await readFile(join(base,'probe-meta.json')));
const rows=1280, visible=12, results={};
const hashWords=(hash,a)=>hash.update(Buffer.from(Int32Array.from(a).buffer));
for(const mode of ['js','scan','lean']){
  let wasm;
  if(mode!=='js'){
    const entry=join(base,mode,'spreadsheet-counted');
    const {default:createModule}=await import(pathToFileURL(entry+'.mjs'));
    wasm=await createModule({wasmBinary:await readFile(entry+'.wasm')});
    assert.equal(wasm._sheet_scheduler_mode(),mode==='scan'?0:4);
    assert.equal(wasm._sheet_experiment_flags(),mode==='scan'?1:11);
  }
  const snapshot=()=>wasm && Uint32Array.from(new Uint32Array(wasm.HEAP32.buffer,wasm._sheet_lifetime_counts(),groups*stages.length*width));
  results[mode]={};
  for(const scenario of ['dense','sparse','switch']){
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
    const before=snapshot(), statsBefore=engine.stats();
    const batches=makeTrace(rows,scenario,REPLAY_BATCH_COUNTS[scenario],REPLAY_SEED);
    let effectiveTotal=0;
    for(const batch of batches){
      const expectedEffective=oracle.apply(batch);
      app.apply(batch);
      assert.equal(effective,expectedEffective);
      assert.deepEqual(engine.collect(0,rows),full());
      const next=Array.from(oracle.collect(0,visible));
      assert.deepEqual(Array.from(app.snapshot()),next);
      const changed=next.some((v,i)=>v!==previous[i]);
      assert.deepEqual(notices,changed?[next]:[]);
      notices.length=0;previous=next;
      effectiveTotal+=effective;
      hashWords(hash,[batch.length,...batch.flat(),effective,Number(changed)]);
      hashWords(hash,full());
    }
    const after=snapshot(), statsAfter=engine.stats();
    const record={effective:effectiveTotal,sha256:hash.digest('hex'),statsDelta:Object.fromEntries(Object.keys(statsBefore).map(k=>[k,statsAfter[k]-statsBefore[k]]))};
    if(wasm){
      record.histograms={};
      for(let g=0;g<groups;g++)for(let s=0;s<stages.length;s++){
        const histogram={};
        for(let rc=0;rc<width;rc++){
          const i=(g*stages.length+s)*width+rc, n=after[i]-before[i];
          if(n)histogram[rc]=n;
        }
        if(Object.keys(histogram).length)record.histograms[g+':'+stages[s]]=histogram;
      }
    }
    app.dispose();
    assert.equal(engine.stats().liveNodes,0);
    assert.equal(engine.stats().attachments,0);
    if(wasm)assert.equal(record.sha256,results.js[scenario].sha256);
    results[mode][scenario]=record;
  }
}
console.log(JSON.stringify(results,null,2));
