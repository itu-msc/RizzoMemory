import assert from 'node:assert/strict';
import {createHash} from 'node:crypto';
import {pathToFileURL} from 'node:url';
import {join} from 'node:path';
import {readFile} from 'node:fs/promises';
const [scratch,out]=process.argv.slice(2);
const web=join(scratch,'lean-ready/web');
const {createWasmEngine}=await import(pathToFileURL(join(web,'src/spreadsheet/wasm-engine.js')));
const {createOracle,makeTrace,REPLAY_BATCH_COUNTS,REPLAY_SEED}=await import(pathToFileURL(join(web,'src/spreadsheet/workbook.js')));
const fields={
  scheduler:['edge_links','edge_unlinks','enqueues','fallbacks','relabels','live_edges','index_bytes'],
  destination:['destination_attempts','destination_hits'],
  clock_delta:['scan_visits','candidate_visits','wait_edge_visits','dependent_edge_visits','enqueue_attempts','index_live_bytes','index_reserved_bytes','index_peak_bytes','index_peak_live_bytes','index_peak_reserved_bytes','delta_attempts','delta_refreshes','delta_nodes','delta_stable_hits','delta_spills','delta_mask_updates','delta_trigger_adds','delta_trigger_removes','delta_scratch_bytes','delta_scratch_peak_bytes','delta_refresh_edge_links','delta_refresh_edge_unlinks','delta_refresh_trigger_adds','delta_refresh_trigger_removes'],
  ready_block:['relabel_visits','epoch_reset_visits','index_clear_visits','queue_moves','wait_rehashes','wait_rehash_slots','wait_rehash_edges','block_visits','order_steps','tree_steps','block_splits','block_merges','block_redistributions','block_moves','block_activations','block_count','block_peak_bytes']
};
const modules={};
for(const mode of ['baseline','front']) {
  const dir=join(out,mode);
  const {default:instantiate}=await import(pathToFileURL(join(dir,'spreadsheet-counted.mjs')));
  const wasmBinary=await readFile(join(dir,'spreadsheet-counted.wasm'));
  modules[mode]=()=>instantiate({wasmBinary});
}
const rows=1280,results={};
function stats(wasm,engine) {
  const result={...engine.stats()};
  for(const [kind,names] of Object.entries(fields)){
    const ptr=wasm['_sheet_'+kind+'_stats_data']()>>>0;
    names.forEach((f,i)=>result[f]=wasm.HEAP32[(ptr>>>2)+i]);
  }
  return result;
}
for(const scenario of ['dense','sparse','switch','churn','diamond']) {
  const actions=makeTrace(rows,scenario,REPLAY_BATCH_COUNTS[scenario],REPLAY_SEED).flat();
  const reports={};
  for(const [mode,instantiate] of Object.entries(modules)){
    const wasm=await instantiate();
    const oracle=createOracle(rows);
    const engine=createWasmEngine(wasm,rows);
    const hash=createHash('sha256'),initial=stats(wasm,engine);
    for(const action of actions){
      const n=oracle.apply([action]);
      assert.equal(engine.apply([action]),n);
      const cells=engine.collect(0,rows);
      assert.deepEqual(cells,oracle.collect(0,rows));
      const b=Buffer.alloc(4); b.writeInt32LE(n);
      hash.update(b);
      hash.update(Buffer.from(cells.buffer,cells.byteOffset,cells.byteLength));
    }
    const final=stats(wasm,engine);
    engine.dispose();
    const disposed=stats(wasm,engine);
    assert.equal(disposed.liveNodes,0); assert.equal(disposed.live_edges,0); assert.equal(disposed.attachments,0);
    reports[mode]={sha256:hash.digest('hex'),initial,final,disposed};
  }
  assert.equal(reports.baseline.sha256,reports.front.sha256);
  for(const stage of ['initial','final','disposed']){
    const {order_steps:a,...base}=reports.baseline[stage],{order_steps:b,...front}=reports.front[stage];
    assert.deepEqual(base,front);
    if(scenario!=='dense') assert.equal(a,b);
  }
  if(scenario==='dense'){
    assert.equal(reports.baseline.final.order_steps-reports.baseline.initial.order_steps,242827);
    assert.equal(reports.front.final.order_steps-reports.front.initial.order_steps,0);
  }
  results[scenario]={actions:actions.length,reports};
}
console.log(JSON.stringify(results,null,2));
