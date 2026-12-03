import assert from "node:assert/strict";
import { createHash } from "node:crypto";
import { readFile, writeFile } from "node:fs/promises";
import { spawnSync } from "node:child_process";
import { dirname, join, resolve } from "node:path";
import { fileURLToPath, pathToFileURL } from "node:url";
import { decode, runCase } from "./replay.mjs";
const here=dirname(fileURLToPath(import.meta.url));
const [phase,scratchArg,fixtureArg,outputArg,order="forward",sampleArg="21"]=process.argv.slice(2);
assert.ok(["count","verify","time"].includes(phase) && scratchArg && fixtureArg && outputArg);
assert.ok(["forward","reverse"].includes(order));
const scratch=resolve(scratchArg), fixtures=resolve(fixtureArg), output=resolve(outputArg);
const samples=phase==="time"?Number(sampleArg):0;
if(phase==="time"){
  assert.equal(process.env.CONTINUATION_QUIET_WINDOW,"confirmed");
  assert.ok(Number.isInteger(samples)&&samples>=1&&samples<=101);
}
const sha=data=>createHash("sha256").update(data).digest("hex");
const readJson=async p=>JSON.parse(await readFile(p,"utf8"));
const hashFile=async p=>sha(await readFile(p));
const manifest=await readJson(join(fixtures,"manifest.json"));
assert.deepEqual(manifest,await readJson(join(here,"manifest.json")));
const modes=["product-ready","product-scan","ready-f1-t0","ready-f1-t1","scan-f1-t0","scan-f1-t1","ready-f0-t0","ready-f0-t1"];
const pinned=await readJson(join(here,"artifacts.json"));
for (const [file,hash] of Object.entries(pinned)) assert.equal(await hashFile(join(scratch,file)),hash,file);
const inputs=Object.fromEntries(await Promise.all(["generate.mjs","run.mjs","replay.mjs","manifest.json","artifacts.json"].map(async f=>[f,await hashFile(join(here,f))])));
const fixtureBuffers={};
for(const item of manifest.cases){
  const buf=await readFile(join(fixtures,item.id+".bin"));
  assert.equal(sha(buf),item.sha256);
  fixtureBuffers[item.id]=buf;
}
const checkModes = (result,mode)=>assert.deepEqual([result.scheduler,result.flags],mode.includes("scan")?[0,1]:[4,11]);
const execute=(binary,args,buffer)=>{
  const p=spawnSync(binary,args,{input:buffer,encoding:"utf8",maxBuffer:32*1024*1024});
  assert.equal(p.status,0,p.stderr||p.error?.message);
  return JSON.parse(p.stdout);
};
const ordered=order==="reverse"?modes.slice().reverse():modes;
const cases=[];
if(phase==="count"){
  const pbase=join(scratch,"profile-ready-f1-t1");
  const meta=await readJson(join(pbase,"metadata.json"));
  assert.equal(meta.tail_replacement,1);
  const a=meta.metrics.indexOf("advances"), h=meta.extra.tail_replacement_hits;
  assert.ok(a>=0&&h>0);
  for(const item of manifest.cases){
    const result=execute(join(pbase,"lean-ready/native-profile"),["verify"],fixtureBuffers[item.id]);
    checkModes(result,"ready-f1-t1");
    assert.ok(result.disposed);
    assert.equal(result.verifiedBatches,item.batches);
    assert.equal(result.verifiedResetBatches,item.resets);
    const advances=result.after.metrics[a]-result.before.metrics[a];
    const replacements=result.after.hits[h]-result.before.hits[h];
    assert.equal(replacements,item.rows*item.globals);
    assert.ok(advances>0 && replacements<=advances);
    cases.push({id:item.id,advances,replacements,fraction:replacements/advances,
      profile:replacements*2>=advances?"ready-f1-t1":"ready-f1-t0"});
  }
}else{
  const web=join(scratch,"product-ready/web");
  const {createWorkbook}=await import(pathToFileURL(join(web,"src/spreadsheet/store.js")));
  const {createJsEngine}=await import(pathToFileURL(join(web,"src/spreadsheet/js-engine.js")));
  const {createWasmEngine}=await import(pathToFileURL(join(web,"src/spreadsheet/wasm-engine.js")));
  if(phase==="time"){
    const v=await readJson(process.env.HELDOUT_VERIFICATION);
    assert.equal(v.phase,"verify");assert.deepEqual(v.inputs,inputs);assert.deepEqual(v.artifacts,pinned);
    assert.deepEqual(v.manifest,manifest);
    assert.equal(v.cases.length,manifest.cases.length);
    for(const item of manifest.cases){
      const c=v.cases.find(c=>c.id===item.id);
      for(const mode of modes) for(const kind of ["production","counted"]){
        for(const key of ["native","node"]) {
          const r=c[key][mode][kind];assert.equal(r.verifiedBatches,item.batches);
          assert.equal(r.verifiedResetBatches,item.resets);assert.ok(r.disposed);
        }
      }
      for(const kind of ["production","counted"]) assert.ok(c.node.js[kind].disposed);
    }
  }
  const kinds=phase==="verify"?["production","counted"]:["production"];
  const factories={};
  for(const mode of ["js",...modes]){
    factories[mode]={};
    for(const kind of kinds){
      const counted=kind==="counted";
      if(mode==="js"){factories[mode][kind]={factory:r=>createJsEngine(r,{instrument:counted}),counted};continue;}
      const entry=join(scratch,mode,"web/src/generated",counted?"spreadsheet-counted":"spreadsheet");
      const {default:createModule}=await import(pathToFileURL(entry+".mjs"));
      const wasm=await createModule({wasmBinary:await readFile(entry+".wasm")});
      checkModes({scheduler:wasm._sheet_scheduler_mode(),flags:wasm._sheet_experiment_flags()},mode);
      factories[mode][kind]={factory:r=>createWasmEngine(wasm,r),wasm,counted};
    }
  }
  for(const [index,item] of manifest.cases.entries()){
    const native={},node={},buf=fixtureBuffers[item.id];
    const trace=decode(buf.buffer.slice(buf.byteOffset,buf.byteOffset+buf.byteLength));
    assert.equal(trace.rows,item.rows);assert.equal(trace.batches.length,item.batches);assert.equal(trace.resets.length,item.resets);
    const rotated=[...ordered.slice(index%ordered.length),...ordered.slice(0,index%ordered.length)];
    for(const mode of rotated){
      native[mode]={};
      for(const kind of kinds){
        const r=execute(join(scratch,"native",mode,kind),[samples?String(samples):"verify"],buf);
        checkModes(r,mode);assert.ok(r.disposed);
        if(samples) assert.equal(r.samples.length,samples);
        else {assert.equal(r.verifiedBatches,item.batches);assert.equal(r.verifiedResetBatches,item.resets);}
        native[mode][kind]=r;
      }
    }
    const jsOrder=["js",...rotated];
    for(const mode of jsOrder){
      node[mode]={};
      for(const kind of kinds){
        const {factory,wasm,counted}=factories[mode][kind];
        node[mode][kind]=runCase(factory,createWorkbook,trace,{wasm,counted,samples});
      }
    }
    cases.push({id:item.id,order:rotated,native,node});
  }
}
await writeFile(output,JSON.stringify({phase,order,samples,node:process.version,manifest,inputs,artifacts:pinned,cases},null,2)+"\n",{flag:"wx"});
