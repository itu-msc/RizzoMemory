import assert from 'node:assert/strict';
import {spawnSync} from 'node:child_process';
import {createHash} from 'node:crypto';
import {readFileSync, writeFileSync} from 'node:fs';
import {join} from 'node:path';
import {pathToFileURL} from 'node:url';
import {gzipSync, gunzipSync} from 'node:zlib';
const [scratch,out]=process.argv.slice(2);
const {createOracle,makeTrace,SIZES,SCENARIOS,REPLAY_BATCH_COUNTS,REPLAY_SEED,WIDTH,MAX_BATCH} =
  await import(pathToFileURL(join(scratch,'web/src/spreadsheet/workbook.js')));
const fields=JSON.parse(readFileSync(join(scratch,'fields.json')));
const prior=JSON.parse(gunzipSync(readFileSync(join(scratch,'prior.json.gz')))).outputs.ready4.records;
const counts = v => Object.fromEntries(fields.map((k,i)=>[k,v[i]]));
const diff = (a,b) => Object.fromEntries(fields.map(k=>[k,b[k]-a[k]]));
const signature = v => Object.fromEntries(Object.entries(v).filter(([k])=>!k.includes('bytes')));
const hash=createHash('sha256');
const summary={};
function resetBatches(rows,batches) {
  const touched=new Map();
  for(const batch of batches)for(const a of batch)touched.set(a[0]*rows+a[1],a);
  const edits=[];
  for(const [kind,row,final] of touched.values()){
    const original=kind===0?row%31:kind===1?-(row%17):0;
    if(final!==original)edits.push([kind,row,original]);
  }
  const resets=[];
  for(let i=0;i<edits.length;i+=MAX_BATCH)resets.push(edits.slice(i,i+MAX_BATCH));
  return resets;
}
for(const rows of SIZES)for(const scenario of SCENARIOS){
  const batches=makeTrace(rows,scenario,REPLAY_BATCH_COUNTS[scenario],REPLAY_SEED);
  const resets=resetBatches(rows,batches);
  const key=rows+'/'+scenario+'/batch', name=rows+'-'+scenario;
  const input=rows+'\n'+[...batches,...resets].map(b=>[b.length,...b.flat()].join(' ')).join('\n')+'\n';
  const p=spawnSync(join(scratch,'trace-ready4'),[],{input,maxBuffer:128*1024*1024});
  assert.equal(p.status,0,p.stderr.toString().slice(-4000));
  const words=new Int32Array(p.stdout.buffer,p.stdout.byteOffset,p.stdout.length/4);
  let cursor=0;
  function read(n){
    const effective=words[cursor++];
    const stats=counts(words.subarray(cursor,cursor+fields.length));cursor+=fields.length;
    const cells=words.subarray(cursor,cursor+n*WIDTH);cursor+=n*WIDTH;
    return {effective,stats,cells};
  }
  const oracle=createOracle(rows), initial=read(rows);
  assert.deepEqual(initial.cells,oracle.collect(0,rows));
  assert.deepEqual(signature(initial.stats),signature(prior[key].nativeInitial),key+' initial');
  let last=initial.stats;
  const records=[];
  for(const [i,b] of [...batches,...resets].entries()){
    const effective=oracle.apply(b),expected=oracle.collect(0,rows);
    const actual=read(rows),delta=diff(last,actual.stats);
    assert.equal(actual.effective,effective);
    assert.deepEqual(actual.cells,expected);
    if(i<batches.length){
      const old=prior[key].perEvent[i];
      assert.deepEqual(b,old.batch);
      assert.equal(effective,old.effective);
      assert.deepEqual(signature(delta),signature(old.native),key+' '+i);
      hash.update(Buffer.from(Int32Array.from(expected).buffer));
    }
    records.push({batch:b,effective,delta});
    last=actual.stats;
  }
  assert.deepEqual(oracle.collect(0,rows),createOracle(rows).collect(0,rows));
  const disposed=read(0).stats;
  for(const k of ['workbook_nodes','workbook_attachments','live_edges','block_count'])assert.equal(disposed[k],0);
  assert.equal(cursor,words.length);
  writeFileSync(join(out,name+'.trace.gz'),gzipSync(p.stderr));
  writeFileSync(join(out,name+'.input.txt'),input);
  summary[name]={batches:batches.length,resets:resets.length,initial:initial.stats,
    totals:Object.fromEntries(fields.map(k=>[k,records.slice(0,batches.length).reduce((a,r)=>a+r.delta[k],0)])),records,disposed};
  console.log(name,'verified',batches.length,'batches',resets.length,'resets',p.stderr.length,'trace bytes');
}
writeFileSync(join(out,'counts.json.gz'),gzipSync(JSON.stringify({fields,summary,cellDigest:hash.digest('hex')})));
