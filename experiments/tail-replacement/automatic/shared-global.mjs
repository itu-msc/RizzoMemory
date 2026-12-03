// Ordinary global-input equality, sharing, and repeated-lifetime controls.
import assert from 'node:assert/strict';
import { readFile, writeFile } from 'node:fs/promises';
import { join } from 'node:path';
import { pathToFileURL } from 'node:url';
const root=process.argv[2];
const web=join(root,'product-ready','web');
const {createOracle,SIZES}=await import(pathToFileURL(join(web,'src/spreadsheet/workbook.js')));
const {createWorkbook}=await import(pathToFileURL(join(web,'src/spreadsheet/store.js')));
const {createWasmEngine}=await import(pathToFileURL(join(web,'src/spreadsheet/wasm-engine.js')));
const {loadNodeWasm}=await import(pathToFileURL(join(web,'tests/spreadsheet-core.mjs')));
const trace=[
  [[2,0,0]], [[2,0,23],[2,0,23]], [[2,0,23]], [[2,0,-17]],
  [[2,0,0],[2,0,0]], [[2,0,42],[2,0,0]], [[2,0,0]],
];
for(const rows of SIZES){
  const oracle=createOracle(rows);
  const initial=oracle.collect(0,rows);
  const words=[rows,trace.length,...initial];
  for(const batch of trace){
    const effective=oracle.apply(batch);
    words.push(batch.length,effective,...batch.flat(),...oracle.collect(0,rows));
  }
  words.push(0); // The trace has already restored the initial workbook.
  assert.deepEqual(oracle.collect(0,rows),initial);
  const path=join(root,'fixtures',rows+'-global-equality.bin');
  const bytes=Buffer.from(Int32Array.from(words).buffer);
  try{ await writeFile(path,bytes,{flag:'wx'}); }
  catch(e){if(e.code!=='EEXIST')throw e; assert.deepEqual(await readFile(path),bytes);}
}
const results={};
for(const mode of ['product-ready','product-scan','ready-f1-t0','ready-f1-t1','scan-f1-t0','scan-f1-t1','ready-f0-t0','ready-f0-t1']){
  results[mode]={};
  for(const counted of [false,true]){
    const wasm=await loadNodeWasm(counted,join(root,mode,'web/src/generated'));
    let cases=[];
    for(const rows of SIZES) for(let lifetime=0;lifetime<3;lifetime++){
      const engine=createWasmEngine(wasm,rows);
      let effective;
      const app=createWorkbook({...engine,apply(batch){return effective=engine.apply(batch);}},rows,{start:rows-12,count:12});
      const oracle=createOracle(rows);
      const notices=[];
      app.subscribe(words=>notices.push(Array.from(words)));
      const liveEdges=()=>new Int32Array(wasm.HEAP32.buffer,wasm._sheet_scheduler_stats_data(),7)[5];
      const baseline=engine.stats();
      const baselineEdges=counted?liveEdges():undefined;
      const initial=oracle.collect(0,rows);
      assert.deepEqual(engine.collect(0,rows),initial);
      let previous=Array.from(app.snapshot());
      const checks=[];
      for(const batch of trace){
        const expectedEffective=oracle.apply(batch);
        const before=engine.stats();
        app.apply(batch);
        assert.equal(effective,expectedEffective);
        assert.deepEqual(engine.collect(0,rows),oracle.collect(0,rows));
        const next=Array.from(oracle.collect(rows-12,12));
        assert.deepEqual(Array.from(app.snapshot()),next);
        assert.deepEqual(notices,next.some((v,i)=>v!==previous[i])?[next]:[]);
        previous=next;
        notices.length=0;
        const after=engine.stats();
        assert.equal(after.liveNodes,baseline.liveNodes);
        assert.equal(after.attachments,0);
        if(counted){
          assert.equal(after.derivedComputations-before.derivedComputations,rows*effective);
          assert.equal(liveEdges(),baselineEdges);
        }
        checks.push({effective,derived:counted?after.derivedComputations-before.derivedComputations:undefined});
      }
      assert.deepEqual(oracle.collect(0,rows),initial);
      app.dispose();
      const disposed=engine.stats();
      assert.equal(disposed.liveNodes,0);
      assert.equal(disposed.attachments,0);
      if(counted) assert.equal(liveEdges(),0);
      cases.push({rows,lifetime,checks,disposed});
    }
    results[mode][counted?'counted':'production']=cases;
  }
}
console.log(JSON.stringify(results,null,2));
