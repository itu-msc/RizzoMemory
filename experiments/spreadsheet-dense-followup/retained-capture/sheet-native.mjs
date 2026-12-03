import assert from "node:assert/strict";
import {spawnSync} from "node:child_process";
import {createHash} from "node:crypto";
import {pathToFileURL} from "node:url";
import {join} from "node:path";
const [scratch, out] = process.argv.slice(2);
const {createOracle, makeTrace, REPLAY_BATCH_COUNTS, REPLAY_SEED, SCENARIOS, SIZES, WIDTH} =
    await import(pathToFileURL(join(scratch,"lean-ready/web/src/spreadsheet/workbook.js")));
const results = {};
for (const rows of SIZES) for (const scenario of SCENARIOS) for (const individual of [false,true]) {
    let batches = makeTrace(rows,scenario,REPLAY_BATCH_COUNTS[scenario],REPLAY_SEED);
    if(individual) batches = batches.flat().map(action=>[action]);
    const oracle = createOracle(rows);
    const size = (1+rows*WIDTH)*4;
    const expected = Buffer.alloc(batches.length*size);
    const input = [String(rows)];
    for (const [i,batch] of batches.entries()) {
        input.push(String(batch.length),...batch.map(a=>a.join(" ")));
        expected.writeInt32LE(oracle.apply(batch),i*size);
        const cells = oracle.collect(0,rows);
        Buffer.from(cells.buffer,cells.byteOffset,cells.byteLength).copy(expected,i*size+4);
    }
    const sha256 = createHash("sha256").update(expected).digest("hex");
    for(const mode of ["lean-scan-retained-capture","lean-ready-retained-capture","lean-ready-no-dest-retained-capture"]) {
        const p=spawnSync(join(out,mode),[],{input:input.join("\n")+"\n",maxBuffer:expected.length+1024*1024});
        assert.equal(p.status,0,p.stderr.toString());
        assert.equal(p.stderr.toString(),"");
        assert.ok(expected.equals(p.stdout),`${mode} ${rows} ${scenario} ${individual} differs from oracle`);
        results[mode] ??= [];
        results[mode].push({rows,scenario,individual,batches:batches.length,sha256});
    }
}
console.log(JSON.stringify(results,null,2));
