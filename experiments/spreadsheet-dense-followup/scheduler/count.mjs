// Counts only. The original workbook, oracle, generated C and hosts are reused.
import assert from 'node:assert/strict';
import {spawnSync} from 'node:child_process';
import {pathToFileURL} from 'node:url';
import {join} from 'node:path';
import {readFile} from 'node:fs/promises';
const [archive, ...bins] = process.argv.slice(2);
const web = join(archive, 'lean-ready/web');
const {createJsEngine} = await import(pathToFileURL(join(web,'src/spreadsheet/js-engine.js')));
const {createWasmEngine} = await import(pathToFileURL(join(web,'src/spreadsheet/wasm-engine.js')));
const {createOracle, makeTrace, REPLAY_BATCH_COUNTS, REPLAY_SEED} = await import(pathToFileURL(join(web,'src/spreadsheet/workbook.js')));
const rows = 1280;
const diff = (before, after) => Object.fromEntries(Object.keys(before).map(k=>[k, after[k]-before[k]]));
function hash(words) {let h=2166136261; for(const w of words)h=Math.imul(h^w,16777619);return h>>>0;}
const outputs={};
for (const scenario of ['dense','sparse','switch','churn','diamond']) {
 const batches=makeTrace(rows,scenario,REPLAY_BATCH_COUNTS[scenario],REPLAY_SEED);
 const actions=batches.flat();
 const oracle=createOracle(rows);
 const js=createJsEngine(rows,{instrument:true});
 const before=js.stats();
 const expected=[];
 for(const action of actions){
  const effective=oracle.apply([action]);
  assert.equal(js.apply([action]),effective);
  assert.deepEqual(js.collect(0,rows),oracle.collect(0,rows));
  expected.push([effective,hash(oracle.collect(0,rows))]);
 }
 const result={actions:actions.length, js:diff(before,js.stats()), native:{}, wasm:{}};
 js.dispose(); assert.equal(js.stats().liveNodes,0);
 for(const bin of bins) {
  const p=spawnSync(bin,[],{input: rows+'\n'+actions.map(a=>a.join(' ')).join('\n')+'\n',encoding:'utf8'});
  assert.equal(p.status,0,p.stderr);
  const {initial,events,final,disposed}=JSON.parse(p.stdout);
  assert.deepEqual(events,expected);
  assert.equal(disposed.live_edges,0); assert.equal(disposed.nodes,0);
  const totals=diff(initial,final);
  result.native[bin.split('/').at(-1)]={initial,totals,disposed};
 }
 for(const mode of ['published-scan','published-ready','lean-ready']) {
  const dir=join(archive,mode,'web/src/generated');
  const {default: instantiate}=await import(pathToFileURL(join(dir,'spreadsheet-counted.mjs')));
  const wasm=await instantiate({wasmBinary:await readFile(join(dir,'spreadsheet-counted.wasm'))});
  const engine=createWasmEngine(wasm,rows);
  const a=engine.stats();
  for(const [i,action] of actions.entries()){
   assert.equal(engine.apply([action]),expected[i][0]);
   assert.equal(hash(engine.collect(0,rows)),expected[i][1]);
  }
  result.wasm[mode]=diff(a,engine.stats());
  engine.dispose();assert.equal(engine.stats().liveNodes,0);
 }
 outputs[scenario]=result;
}
console.log(JSON.stringify(outputs,null,2));
