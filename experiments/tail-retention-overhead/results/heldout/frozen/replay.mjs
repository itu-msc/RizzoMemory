// Shared Node/Chromium replay; no timing functions run in verify mode.
export function check(ok, context) { if (!ok) throw Error(context); }
export function same(a,b,context) {
  check(a.length===b.length && a.every((v,i)=>v===b[i]),context);
}
export function decode(bytes) {
  const view = new DataView(bytes);
  let pos=0;
  const word=()=>{ const n=view.getInt32(pos,true);pos+=4;return n; };
  const rows=word(),n=word();
  const cells=()=>Array.from({length:rows*8},word);
  const initial=cells();
  const list=count=>Array.from({length:count},()=>{
    const count=word(),effective=word();
    return {edits:Array.from({length:count},()=>[word(),word(),word()]),effective,cells:cells()};
  });
  const batches=list(n),resets=list(word());
  check(pos===view.byteLength,"fixture length");
  return {rows,initial,batches,resets};
}
export function runCase(factory, createWorkbook, fixture, options) {
  const {rows,initial,batches,resets}=fixture;
  const {counted=false,wasm=null,samples=0}=options;
  const count=12, start=0;
  const engine=factory(rows);
  let effective;
  const app=createWorkbook({...engine,apply(batch){ return effective=engine.apply(batch); }},rows,{start,count});
  const notices=[];
  let observe=true;
  app.subscribe(words=>{if(observe) notices.push(Array.from(words));});
  const projection=cells=>cells.slice(start*8,(start+count)*8);
  const full=(expected,context)=>same(engine.collect(0,rows),expected,context);
  const visible=expected=>same(app.snapshot(),projection(expected),"visible projection");
  const verify=()=>{
    let previous=projection(initial);
    full(initial,"initial workbook"); visible(initial);
    for(const b of [...batches,...resets]){
      app.apply(b.edits);
      check(effective===b.effective,"effective input count");
      full(b.cells,"full workbook after batch");
      visible(b.cells);
      const next=projection(b.cells);
      const changed=next.some((v,i)=>v!==previous[i]);
      check(notices.length===Number(changed),"notification count");
      if(changed) same(notices[0],next,"notification values");
      notices.length=0;
      previous=next;
    }
    full(initial,"reset workbook");
    return {verifiedBatches:batches.length,verifiedResetBatches:resets.length};
  };
  const result=verify();
  if(samples){
    check(!counted,"never time counted engine");
    observe=false;
    result.samples=[];
    for(let i=0;i<samples+3;i++){
      full(initial,"initial timed replay");
      const records=[];
      const started=performance.now();
      for(const b of batches) records.push(app.measure(b.edits));
      const outer=performance.now()-started;
      full(batches.at(-1).cells,"timed replay final");
      const sums=Object.fromEntries(["core","bridge","total"].map(k=>[k,records.reduce((n,r)=>n+r[k],0)]));
      if(i>=3) result.samples.push({...sums,outer,batches:records});
      for(const b of resets) app.apply(b.edits);
    }
    full(initial,"timed reset workbook");
  }
  app.dispose();
  const stats=engine.stats();
  check(stats.liveNodes===0 && stats.attachments===0,"dispose");
  if(counted && wasm){
    check(new Int32Array(wasm.HEAP32.buffer,wasm._sheet_scheduler_stats_data(),7)[5]===0,"released index");
  }
  if(stats.liveEdges!==undefined) check(stats.liveEdges===0,"released JS edges");
  return {...result,disposed:true};
}
