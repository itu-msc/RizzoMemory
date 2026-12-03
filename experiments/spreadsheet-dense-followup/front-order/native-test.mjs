import assert from 'node:assert/strict';
import {spawnSync} from 'node:child_process';
import {createHash} from 'node:crypto';
import {pathToFileURL} from 'node:url';
import {join} from 'node:path';
const [scratch, out] = process.argv.slice(2);
const web = join(scratch,'lean-ready/web');
const {createJsEngine} = await import(pathToFileURL(join(web,'src/spreadsheet/js-engine.js')));
const {createOracle, makeTrace, REPLAY_BATCH_COUNTS, REPLAY_SEED} = await import(pathToFileURL(join(web,'src/spreadsheet/workbook.js')));
const rows=1280;
const results={};
for(const scenario of ['dense','sparse','switch','churn','diamond']) {
  const actions=makeTrace(rows,scenario,REPLAY_BATCH_COUNTS[scenario],REPLAY_SEED).flat();
  const oracle=createOracle(rows), js=createJsEngine(rows,{instrument:true});
  const expected=Buffer.alloc(actions.length*(1+rows*8)*4);
  for(const [i,action] of actions.entries()) {
    const n=oracle.apply([action]);
    assert.equal(js.apply([action]),n);
    const cells=oracle.collect(0,rows);
    assert.deepEqual(js.collect(0,rows),cells);
    expected.writeInt32LE(n,i*(1+rows*8)*4);
    Buffer.from(cells.buffer,cells.byteOffset,cells.byteLength).copy(expected,(i*(1+rows*8)+1)*4);
  }
  js.dispose(); assert.equal(js.stats().liveNodes,0);
  const reports={};
  for(const build of ['prod','counted','sanitized-prod','sanitized-counted']) {
    for(const variant of ['baseline','front']) {
      const name=variant+'-'+build;
      const p=spawnSync(join(out,name),[],{input: rows+'\n'+actions.map(a=>a.join(' ')).join('\n')+'\n',maxBuffer: expected.length+1024*1024});
      assert.equal(p.status,0,p.stderr.toString());
      assert.ok(expected.equals(p.stdout),name+' '+scenario+' differed from oracle');
      const counters=JSON.parse(p.stderr.toString());
      assert.equal(counters.disposed.nodes,0);
      if(build.endsWith('counted')) assert.equal(counters.disposed.live_edges,0);
      reports[name]={sha256:createHash('sha256').update(p.stdout).digest('hex'),...counters};
    }
  }
  for(const build of ['counted','sanitized-counted']) {
    const base=reports['baseline-'+build], front=reports['front-'+build];
    for(const stage of ['initial','final','disposed']) {
      const {order_steps:a,...restA}=base[stage], {order_steps:b,...restB}=front[stage];
      assert.deepEqual(restA,restB);
      assert.ok(b<=a);
      if(scenario!=='dense') assert.equal(a,b);
    }
    if(scenario==='dense') {
      assert.equal(base.final.order_steps-base.initial.order_steps,242827);
      assert.equal(front.final.order_steps-front.initial.order_steps,0);
      assert.equal(front.final.first_global_events,13);
    }
  }
  results[scenario]={actions:actions.length,reports};
}
console.log(JSON.stringify(results,null,2));
