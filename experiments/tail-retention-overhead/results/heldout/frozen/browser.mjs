// Real Chromium execution of the pinned workbook engine and store. This is a
// core/bridge fixture, not the product DOM (its reset API accepts 128/1280 only).
import assert from "node:assert/strict";
import { createHash } from "node:crypto";
import { createServer } from "node:http";
import { readFile, writeFile } from "node:fs/promises";
import { dirname, join, resolve } from "node:path";
import { fileURLToPath,pathToFileURL } from "node:url";
const here=dirname(fileURLToPath(import.meta.url));
const [phase,scratchArg,fixtureArg,outputArg,order="forward",sampleArg="21"]=process.argv.slice(2);
assert.ok(["verify","time"].includes(phase) && scratchArg && fixtureArg && outputArg);
assert.ok(["forward","reverse"].includes(order));
const scratch=resolve(scratchArg), fixtures=resolve(fixtureArg), output=resolve(outputArg);
const samples=phase==="time"?Number(sampleArg):0;
if(samples||phase==="time"){
  assert.equal(process.env.CONTINUATION_QUIET_WINDOW,"confirmed");
  assert.ok(Number.isInteger(samples)&&samples>=1&&samples<=101);
}
const sha=data=>createHash("sha256").update(data).digest("hex");
const readJson=async p=>JSON.parse(await readFile(p,"utf8"));
const manifest=await readJson(join(fixtures,"manifest.json"));
assert.deepEqual(manifest,await readJson(join(here,"manifest.json")));
const pinned=await readJson(join(here,"artifacts.json"));
const modes=["product-ready","product-scan","ready-f1-t0","ready-f1-t1","scan-f1-t0","scan-f1-t1","ready-f0-t0","ready-f0-t1"];
const inputs=Object.fromEntries(await Promise.all(["browser.mjs","replay.mjs","manifest.json","artifacts.json"].map(async f=>[f,sha(await readFile(join(here,f)))])));
const chrome="/tmp/rizzo-web.hFZAnf/playwright/chromium_headless_shell-1255/chrome-headless-shell-linux64/chrome-headless-shell";
const toolchain={node:sha(await readFile(process.execPath)),chromium:sha(await readFile(chrome))};
assert.equal(toolchain.node,"7fde7b8afa198da66257f42ee2001d874c7355631e6d1579a5fb5ef1f246df4c");
assert.equal(toolchain.chromium,"24eb0a14de64ab0c9c2e283a5512ca817db64af8fd853cdb4d818f19a8e23b9b");
const files=new Map([["/",{body:Buffer.from("<!doctype html><title>Held-out workbook core</title>"),type:"text/html"}],
  ["/replay.mjs",{body:await readFile(join(here,"replay.mjs")),type:"text/javascript"}]]);
for(const [file,hash] of Object.entries(pinned)){
  const body=await readFile(join(scratch,file));assert.equal(sha(body),hash,file);
  if(file.includes("/web/src/spreadsheet/") && file.endsWith(".js") || file.includes("/web/src/generated/spreadsheet") && /\.(mjs|wasm)$/.test(file)){
    files.set("/"+file,{body,type:file.endsWith(".wasm")?"application/wasm":"text/javascript"});
  }
}
for(const item of manifest.cases){
  const body=await readFile(join(fixtures,item.id+".bin"));assert.equal(sha(body),item.sha256);
  files.set("/"+item.id+".bin",{body,type:"application/octet-stream"});
}
if(phase==="time"){
  const v=await readJson(process.env.HELDOUT_BROWSER_VERIFICATION);
  assert.equal(v.phase,"verify");assert.deepEqual(v.inputs,inputs);
  assert.deepEqual(v.artifacts,pinned);assert.deepEqual(v.toolchain,toolchain);assert.deepEqual(v.manifest,manifest);
  assert.equal(v.cases.length,manifest.cases.length);
  for(const item of manifest.cases){
    const c=v.cases.find(c=>c.id===item.id);
    for(const mode of ["js",...modes]) for(const kind of ["production","counted"]){
      const r=c.results[mode][kind];assert.equal(r.verifiedBatches,item.batches);
      assert.equal(r.verifiedResetBatches,item.resets);assert.ok(r.disposed);
    }
  }
}
const {chromium}=await import(pathToFileURL(join(scratch,"browser/node_modules/playwright/index.mjs")));
const server=createServer((request,response)=>{
  const file=files.get(request.url);
  if(!file){response.writeHead(404);response.end();return;}
  response.writeHead(200,{"Content-Type":file.type,"Cross-Origin-Opener-Policy":"same-origin",
    "Cross-Origin-Embedder-Policy":"require-corp"});
  response.end(file.body);
});
await new Promise(resolve=>server.listen(0,"127.0.0.1",resolve));
let browser;
try{
  browser=await chromium.launch({executablePath:chrome});
  const page=await browser.newPage();
  const errors=[];page.on("pageerror",e=>errors.push(e.message));
  await page.goto("http://127.0.0.1:"+server.address().port);
  const kinds=phase==="verify"?["production","counted"]:["production"];
  const names=order==="reverse"?modes.slice().reverse():modes;
  const cases=await page.evaluate(async({manifest,kinds,names,samples})=>{
    if(!crossOriginIsolated) throw Error("not cross origin isolated");
    const {decode, runCase, check}=await import("/replay.mjs");
    const {createWorkbook}=await import("/product-ready/web/src/spreadsheet/store.js");
    const {createJsEngine}=await import("/product-ready/web/src/spreadsheet/js-engine.js");
    const {createWasmEngine}=await import("/product-ready/web/src/spreadsheet/wasm-engine.js");
    const factories={};
    for(const mode of ["js",...names]){
      factories[mode]={};
      for(const kind of kinds){
        const counted=kind==="counted";
        if(mode==="js"){factories[mode][kind]={factory:r=>createJsEngine(r,{instrument:counted}),counted};continue;}
        const entry="/"+mode+"/web/src/generated/"+(counted?"spreadsheet-counted":"spreadsheet");
        const {default:createModule}=await import(entry+".mjs");
        const response=await fetch(entry+".wasm");
        check(response.ok,"wasm fetch");
        const wasm=await createModule({wasmBinary:await response.arrayBuffer()});
        check(wasm._sheet_scheduler_mode()===(mode.includes("scan")?0:4),"scheduler");
        check(wasm._sheet_experiment_flags()===(mode.includes("scan")?1:11),"flags");
        factories[mode][kind]={factory:r=>createWasmEngine(wasm,r),wasm,counted};
      }
    }
    const cases=[];
    for(const [i,item] of manifest.cases.entries()){
      const response=await fetch("/"+item.id+".bin");check(response.ok,"fixture fetch");
      const fixture=decode(await response.arrayBuffer());
      check(fixture.rows===item.rows && fixture.batches.length===item.batches && fixture.resets.length===item.resets,"fixture dimensions");
      const ordered=["js",...names.slice(i%names.length),...names.slice(0,i%names.length)];
      const results={};
      for(const mode of ordered){
        results[mode]={};
        for(const kind of kinds){
          const options=factories[mode][kind];
          results[mode][kind]=runCase(options.factory,createWorkbook,fixture,{...options,samples});
        }
      }
      cases.push({id:item.id,order:ordered,results});
    }
    return cases;
  },{manifest,kinds,names,samples});
  assert.deepEqual(errors,[]);
  await writeFile(output,JSON.stringify({phase,order,samples,chromium:browser.version(),toolchain,manifest,inputs,artifacts:pinned,cases},null,2)+"\n",{flag:"wx"});
}finally{
  if(browser) await browser.close();
  await new Promise(resolve=>server.close(resolve));
}
