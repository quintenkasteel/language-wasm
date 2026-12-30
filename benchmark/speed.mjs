// Run after stack run wasm-optimizations. Compare identical return values.
import assert from 'node:assert/strict'
import { readFileSync } from 'node:fs'
import { connect } from '../js/bridge.mjs'

const bytes = readFileSync('opt-speed.wasm')
const { api, instance:{exports:w} } = await connect(bytes, {imports:[],exports:[
  ['advance',['i32','i32'],['i32']],
  ['summarize',['i32','i32','i32'],['i32']]
]})
const n = 1_000_000
const data = new Int32Array(w.memory.buffer,0,n)
let seed = 833
for (let i=0;i<n;i++) data[i] = seed = (Math.imul(seed,1664525)+1013904223)|0

function fold(xs,acc) {
  for (let i=0;i<xs.length;i++) {
    const y = (Math.imul(xs[i],3)+7)|0
    const z = y & 65535
    acc = (acc + (z & ~(y>>31) & ((z-50000)>>31)))|0
  }
  return acc
}
function jump(x,count) {
  let a = 1664525, b = 1013904223
  while(count>0) {
    if (count&1) x = (Math.imul(x,a)+b)|0
    b = Math.imul(b,a+1)
    a = Math.imul(a,a)
    count >>>= 1
  }
  return x
}
function queries(fn,x) {
  for (let i=0;i<50000;i++) x = fn(x,n+i)
  return x
}
function short(fn,x) {
  for (let i=0;i<100000;i++) x = fn(x,i&7,i)
  return x
}
function summary(x,count,h) {
  for (let i=0;i<count;i++) {
    x = (x+12)|0
    h = (Math.imul(h,31)+x)|0
  }
  return h
}
const suites = {
  packed: {js:x=>fold(data,x),scalar:x=>w.small(x,n,0),simd:x=>w.smallV(x,n,0)},
  summary: {js:x=>summary(x,n,0),wasm:x=>api.summarize(x,n,0)},
  jump: {js:x=>queries(jump,x),raw:x=>queries(w.advance,x),checked:x=>queries(api.advance,x)},
  short: {js:x=>short(summary,x),raw:x=>short(w.summarize,x),checked:x=>short(api.summarize,x)}
}
const samples = {}
for (const [suite,group] of Object.entries(suites)) {
  const keys = Object.keys(group)
  const times = samples[suite] = Object.fromEntries(keys.map(k=>[k,[]]))
  for (let r=0;r<42;r++) {
    let expected
    for (let i=0;i<keys.length;i++) {
      const key = keys[(i+r)%keys.length]
      const fn = group[key]
      const input = (seed+r)|0
      const start = performance.now()
      const answer = fn(input)
      const elapsed = performance.now()-start
      if (r>=12) times[key].push(elapsed)
      if (i===0) expected = answer
      else assert.equal(answer,expected)
    }
  }
}
console.log(JSON.stringify({version:process.version,samples}))
