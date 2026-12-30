import assert from 'node:assert/strict'
import {readFileSync,writeFileSync} from 'node:fs'
import {execFileSync} from 'node:child_process'
import {gzipSync} from 'node:zlib'
import {performance} from 'node:perf_hooks'

const all = ['js','native','release','binaryen','rust','assembly','assemblySIMD','moon']
const N = 262144
const median = xs => {
  const sorted = xs.slice().sort((x,y)=>x-y)
  const half = sorted.length>>1
  return (sorted[half]+sorted[(sorted.length-1)>>1])/2
}
const next = x => Math.imul(x,31)^19
function reference(seed,n,data) {
  let x=seed, fold=seed, hash=0
  for (let i=0;i<n;i++) {
    x=next(x)
    hash=(Math.imul(hash,16777619)+x)|0
    const y = (3*data[i]+7)|0
    if (y>0 && (y&65535)<50000) fold=(fold+(y&65535))|0
  }
  return {run:x,report:x,boundary:x,fold,hash}
}
function worker(name,preflight) {
  const js=name==='js'
  const bytes=readFileSync(js?'kernels.js.txt':'out/'+name+'.wasm')
  let seen=0,hash=0,trace=null
  function observe(x) {
    if (trace) trace.push(x)
    seen++
    hash=(Math.imul(hash,16777619)+x)|0
  }
  const start=performance.now()
  const compiled=js ? new Function('observe',bytes.toString()) : new WebAssembly.Module(bytes)
  const linked=performance.now()
  const api=js ? compiled(observe) : new WebAssembly.Instance(compiled,{host:{observe}}).exports
  const ready=performance.now()
  const answer=api.mix(42)
  const first=performance.now()
  assert.equal(answer,next(42))
  const ptr=name==='rust'?api.INPUT.value:0
  const data=js?api.data:new Int32Array(api.memory.buffer,ptr,N)
  let rand=-12345
  for (let i=0;i<N;i++) data[i]=rand=(Math.imul(rand,1664525)+1013904223)|0
  data.set([0,1,-1,2147483647,-2147483648,16664,16665,21843,21844])
  const mix=api.mix
  function boundary(x,n) { for(let i=0;i<n;i++) x=mix(x); return x }
  const jobs={run:api.run,report:api.report,boundary,fold:(x,n)=>api.fold(x,n,ptr)}
  if (preflight) for(const n of [-1,0,1,2,3,4,5,7,8,15,16,17,255,256,257,4095]) {
    const expected=reference(rand,n,data)
    let x=rand
    trace=[]
    for(const [key,fn] of Object.entries(jobs)) assert.equal(fn(rand,n),expected[key],name+' '+key)
    assert.equal(trace.length,Math.max(0,n))
    for (const v of trace) assert.equal(v,x=next(x))
    trace=null
    rand=next(rand)
  }
  if (preflight) return {passed:true}
  const keys=Object.keys(jobs)
  const times=Object.fromEntries(keys.map(k=>[k,[]]))
  for(let r=0;r<48;r++) {
    const seed=next(rand+r)
    const expected=reference(seed,N,data)
    for (let j=0;j<keys.length;j++) {
      const key=keys[(r+j)%keys.length]
      const fn=jobs[key]
      seen=0
      hash=0
      const t=performance.now()
      const answer=fn(seed,N)
      const elapsed=performance.now()-t
      assert.equal(answer,expected[key],name+' '+key)
      assert.equal(seen,key==='report'?N:0)
      assert.equal(hash,key==='report'?expected.hash:0)
      if (r>=24) times[key].push(elapsed)
    }
  }
  const rssKiB=process.resourceUsage().maxRSS
  return {bytes:bytes.length,gzip:gzipSync(bytes).length,
    bufferKiB:data.buffer.byteLength/1024,rssKiB,compile:linked-start,
    instantiate:ready-linked,startup:first-start,
    ...Object.fromEntries(keys.map(k=>[k,median(times[k])]))}
}
if (process.argv[2]==='worker') {
  console.log(JSON.stringify(worker(process.argv[3],process.argv[4]==='check')))
} else {
  const names=process.argv.slice(2)
  const targets=names.length?names:all
  const runs=Number(process.env.RUNS||targets.length)
  assert(Number.isInteger(runs)&&runs>0)
  // Keep tiny edge cases from training the timed JS functions on short
  // slices and keep their allocations out of peak RSS measurements.
  for (const name of targets) {
    assert(all.includes(name))
    execFileSync(process.execPath,['suite.mjs','worker',name,'check'])
  }
  const rows=[]
  for(let r=0;r<runs;r++) {
    for(let i=0;i<targets.length;i++) {
      const name=targets[(i+r)%targets.length]
      assert(all.includes(name))
      const sample=JSON.parse(execFileSync(process.execPath,['suite.mjs','worker',name],{encoding:'utf8'}))
      rows.push({name,runNumber:r+1,...sample})
    }
  }
  const fields=Object.keys(rows[0])
  writeFileSync('out/samples.csv',[fields.join(','),...rows.map(row=>fields.map(k=>row[k]).join(','))].join('\n')+'\n')
  for (const name of targets) {
    const subset=rows.filter(row=>row.name===name)
    console.log(name,fields.slice(2).map(k=>k+'='+median(subset.map(row=>row[k])).toFixed(4)).join(' '))
  }
}
