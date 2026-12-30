// Node benchmark. Build canopy-example and wasm-optimizations first.
import { readFileSync } from 'node:fs'
import assert from 'node:assert/strict'
import { batchI32 } from '../js/bridge.mjs'

const load = async (name,imports) => (await WebAssembly.instantiate(readFileSync(name+'.wasm'),imports)).instance.exports
const fast = await load('opt-fast'), hot = await load('opt-hot'), plain = await load('opt-plain')
const vector = await load('canopy-vector')
let hash, seen
function report(x) { hash = (Math.imul(hash,31)+x)|0; seen++ }
const sync = await load('canopy-inline',{host:{report}})
const send = batchI32(vector.scan,vector.memory,0,4096)
function consume(out,len) { for (let i=0;i<len;i++) report(out[i]) }
const n = 1000000
const data = new Int32Array(fast.memory.buffer,0,n)
const owned = new Int32Array(n)
const target = new Int32Array(n)
const step = x => (Math.imul(x,1664525)+1013904223)|0
let seed = 121
for (let i=0;i<n;i++) owned[i] = data[i] = seed = step(seed)
function makeJobs(data,owned,target) {
return {
  ffi: {
    js(x) { for(let i=0;i<n;i++) report(x=(x+12)|0); return x },
    sync:x=>sync.batch(x,n),
    chunks:x=>send(x,n,consume)
  },
  affine: {
    js(x) { for(let i=0;i<n;i++) target[i] = x = step(x); return x },
    scalar:x=>plain.scan(x,n,0),
    simd:x=>hot.scan(x,n,0)
  },
  fold: {
    js(x) {
      for (let i=0;i<n;i++) {
        const y = (Math.imul(data[i],3)+7)|0
        if (y>0 && (y&65535)<50000) x = (x+(y&65535))|0
      }
      return x
    },
    jsSelect(x) {
      for (let i=0;i<n;i++) {
        const y = (Math.imul(data[i],3)+7)|0
        x = ((y>0) & ((y&65535)<50000)) ? (x+(y&65535))|0 : x
      }
      return x
    },
    jsMask(x) {
      for (let i=0;i<n;i++) {
        const y = (Math.imul(data[i],3)+7)|0
        x = (x + (y & 65535 & -((y>0) & ((y&65535)<50000))))|0
      }
      return x
    },
    jsShift(x) {
      // Zero contributes zero, so a nonnegative mask suffices here.
      for (let i=0;i<n;i++) {
        const y = (Math.imul(owned[i],3)+7)|0
        const z = y & 65535
        x = (x + (z & ~(y>>31) & ((z-50000)>>31)))|0
      }
      return x
    },
    fused:x=>fast.small(x,n,0)
  },
  mix: {
    js(x) {
      for(let i=0;i<n;i++) {
        x = Math.imul(x,31)^19
        x = Math.imul(x,31)^19
        x = Math.imul(x,31)^19
        x = Math.imul(x,31)^19
      }
      return x
    },
    ordinary:x=>fast.repeat(x,n),
    profiled:x=>hot.repeat(x,n)
  }
}
}
const jobs = makeJobs(data,owned,target)
const samples = {}
for (const [suite,group] of Object.entries(jobs)) {
  const keys = Object.keys(group)
  const times = samples[suite] = Object.fromEntries(keys.map(k=>[k,[]]))
  for(let r=0;r<30;r++) {
    let expected
    for(let i=0;i<keys.length;i++) {
      const key = keys[(i+r)%keys.length]
      const fn = group[key]
      hash = 0
      seen = 0
      const start = performance.now()
      const answer = fn((seed+r)|0)
      const elapsed = performance.now()-start
      if (r>=9) times[key].push(elapsed)
      const result = [answer,hash,seen]
      if (i===0) expected = result
      else assert.deepEqual(result,expected)
      if (suite==='affine' && key!=='js') {
        const view = new Int32Array((key==='scalar'?plain:hot).memory.buffer,0,n)
        let x = (seed+r)|0
        for (let k=0;k<n;k++) if (view[k] !== (x=step(x))) throw Error('scan mismatch')
      }
    }
  }
}
console.log(JSON.stringify({version:process.version,samples}))
