// Generate valid transactions and full oracle snapshots for the existing native driver.
import assert from "node:assert/strict";
import { createHash } from "node:crypto";
import { mkdir, readFile, writeFile } from "node:fs/promises";
import { resolve, join } from "node:path";
import { pathToFileURL } from "node:url";
const [scratchArg, outArg] = process.argv.slice(2);
assert.ok(scratchArg && outArg, "Usage: node generate.mjs SCRATCH NEW_FIXTURE_DIR");
const scratch = resolve(scratchArg), out = resolve(outArg);
const oraclePath = join(scratch, "product-ready/web/src/spreadsheet/workbook.js");
const {createOracle, isValidBatch, MAX_BATCH, WIDTH} = await import(pathToFileURL(oraclePath));
const sha = data => createHash("sha256").update(data).digest("hex");
const cases = [];
await mkdir(out); // Never overwrite a frozen fixture set.
const rowsList = [73, 431, 997];
const plans = [
  {name:"local-only", globalsPerBlock:0, pattern:"striped"},
  {name:"local-striped", globalsPerBlock:1, pattern:"striped"},
  {name:"broadcast-striped", globalsPerBlock:8, pattern:"striped"},
  {name:"broadcast-burst", globalsPerBlock:8, pattern:"burst"},
  {name:"broadcast-heavy", globalsPerBlock:14, pattern:"burst"},
];
for (const rows of rowsList) for (const plan of plans) {
  const id = `${rows}-${plan.name}`;
  const oracle = createOracle(rows);
  const initial = Array.from(oracle.collect(0, rows));
  assert.equal(initial.length, rows * WIDTH);
  const state = [Array.from({length: rows}, (_,r)=>r%31),
    Array.from({length: rows}, (_,r)=>-(r%17)), [0], [0],
    Array(rows).fill(0), Array(rows).fill(0)];
  const touched = new Map();
  let globals = 0, globalTransactions = 0, mixed = 0, switches = 0, children = 0;
  const batches = [];
  function record(edits) {
    assert.ok(isValidBatch(edits, rows));
    let effective = 0, effectiveGlobal = 0, effectiveLocal = 0;
    for (const [kind, row, value] of edits) {
      if (state[kind][row] !== value) {
        effective++;
        if (kind === 2) effectiveGlobal++;
        if (kind === 0 || kind === 1 || kind === 4 || kind === 5) effectiveLocal++;
        if (kind === 4) switches++;
        if (kind === 5) children++;
      }
      state[kind][row] = value;
      touched.set(kind * rows + row, [kind,row,value]);
    }
    assert.equal(oracle.apply(edits), effective);
    globals += effectiveGlobal;
    globalTransactions += Number(effectiveGlobal > 0);
    mixed += Number(effectiveGlobal > 0 && effectiveLocal > 0);
    batches.push({edits,effective,cells:Array.from(oracle.collect(0,rows))});
  }
  for (let block = 0; block < 4; block++) {
    for (let i = 0; i < 16; i++) {
      const n = block * 16 + i;
      const row = n % 4 === 0 ? n % 12 : (n * 37 + block * 19) % rows;
      const second = (row + Math.floor(rows/3)) % rows;
      const stripe = (i+block)%16;
      const g = plan.pattern === "burst" ? i < plan.globalsPerBlock
        : Math.floor((stripe+1)*plan.globalsPerBlock/16) > Math.floor(stripe*plan.globalsPerBlock/16);
      const global = g ? [[2,0,(globals+1)*(globals%2===0?11:-11)]] : [];
      const next = state[4][row] ^ 1;
      const local = i%4 === 0 ? [[4,row,next],[1-next,row,201+n],[next,row,-301-n]]
        : i%4 === 1 ? [[5,row,state[5][row]^1],[0,row,101+n]]
        : i%4 === 2 ? [[0,row,401+n],[0,row,402+n],[1,second,-500-n]]
        : [[1,row,601+n],[0,second,-700-n]];
      // Change the relative order of the global write and local switch/input actions.
      record(n%2 === 0 ? [...global,...local] : [...local,...global]);
    }
    // No real sleeping: idle is a valid zero-action transaction, followed by
    // equal writes, disconnected work, and an equal local write.
    record([]);
    record([[2,0,state[2][0]],[2,0,state[2][0]],[0,0,state[0][0]]]);
    record([[3,0,block+1],[3,0,block+1]]);
    record([[1,0,state[1][0]]]);
  }
  assert.equal(globals, plan.globalsPerBlock*4);
  assert.equal(mixed,globals);
  assert.equal(globalTransactions,globals);
  assert.equal(batches.length,80);
  const resets = [];
  const edits = Array.from(touched.values(), ([kind,row,value]) =>
    [kind,row,kind === 0 ? row%31 : kind === 1 ? -(row%17) : 0])
    .filter(([kind,row,value])=>state[kind][row]!==value);
  for(let i=0;i<edits.length;i+=MAX_BATCH){
    const batch=edits.slice(i,i+MAX_BATCH);
    assert.ok(isValidBatch(batch,rows));
    const effective=oracle.apply(batch);
    assert.equal(effective,batch.length);
    resets.push({edits:batch,effective,cells:Array.from(oracle.collect(0,rows))});
  }
  assert.deepEqual(Array.from(oracle.collect(0,rows)),initial);
  const words=[rows,batches.length,...initial];
  for(const b of batches) words.push(b.edits.length,b.effective,...b.edits.flat(),...b.cells);
  words.push(resets.length);
  for(const b of resets) words.push(b.edits.length,b.effective,...b.edits.flat(),...b.cells);
  const bytes=Buffer.alloc(words.length*4);
  for(let i=0;i<words.length;i++) bytes.writeInt32LE(words[i],i*4);
  await writeFile(join(out,id+".bin"),bytes,{flag:"wx"});
  const actions=batches.reduce((n,b)=>n+b.edits.length,0);
  cases.push({id,rows,...plan,globals,globalTransactions,mixed,switches,children,
    batches:batches.length,actions,effective:batches.reduce((n,b)=>n+b.effective,0),
    idle:batches.filter(b=>b.edits.length===0).length,
    zeroEffective:batches.filter(b=>b.effective===0).length,
    resets:resets.length,sha256:sha(bytes)});
}
const manifest={sourceCommit:"07cd28629c216d8244e5d52abdb98ba15a521766",
  oracleSha256:sha(await readFile(oraclePath)),cases};
await writeFile(join(out,"manifest.json"),JSON.stringify(manifest,null,2)+"\n",{flag:"wx"});
console.log(JSON.stringify(manifest,null,2));
