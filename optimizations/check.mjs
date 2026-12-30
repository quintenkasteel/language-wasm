import assert from 'node:assert/strict'
import { readFileSync } from 'node:fs'
import { batchI32 } from '../js/bridge.mjs'

const step = x => (Math.imul(x,1664525) + 1013904223) | 0
const mix = x => {
  for (let i=0; i<4; i++) x = Math.imul(x,31) ^ 19
  return x
}
const wrap = n => BigInt.asIntN(64,n)
for (const name of ['plain','fast','hot']) {
  const {instance:{exports:w}} = await WebAssembly.instantiate(readFileSync('opt-'+name+'.wasm'))
  const mem = new DataView(w.memory.buffer)
  let seed = 0x7fffffff
  for (let n=0; n<=257; n++) {
    seed = step(seed)
    assert.equal(w.apply(seed),mix(seed))
    assert.equal(w.rare(seed),mix(seed))
    assert.equal(w.project(seed),seed)
    assert.equal(w.repeat(seed,2),mix(mix(seed)))
    const p = n % 17
    for (const [scan,f] of [[w.scan,step],[w.negative,x=> (-4*x-7)|0],[w.constant,()=>-2147483648]]) {
      let x = seed
      const result = scan(x,n,p)
      for (let i=0; i<n; i++) assert.equal(mem.getInt32(p+4*i,true), x = f(x))
      assert.equal(result,x)
    }
    let sum = seed, product = seed, field = 1, wide = BigInt(seed), xor = 0n
    let x = seed
    for (let i=0; i<2*n; i++) {
      x = i%5 === 0 ? 3 : step(x)
      mem.setInt32(p+4*i,x,true)
      const y = (Math.imul(3,x)+7)|0
      if (y>0 && (y&65535)<50000) {
        if (i<n) sum = (sum+(y&65535))|0
        if (i%2) field = (field+(y&65535))|0
      }
      if (i<n && x===3) product = Math.imul(product,3)
    }
    assert.equal(w.small(seed,n,p),sum)
    assert.equal(w.field(1,n,p),field)
    assert.equal(w.product(seed,n,p),product)
    for (let i=0; i<n; i++) {
      const v = mem.getBigInt64(p+8*i,true)
      xor ^= v
      const y = wrap(v*3n+7n)
      if (y>0n && (y&65535n)<50000n) wide = wrap(wide+(y&65535n))
    }
    assert.equal(w.wide(BigInt(seed),n,p),wide)
    assert.equal(w.xor(0n,n,p),xor)
  }
  assert.equal(w.field(9,-1,-1),9)
  assert.throws(()=>w.field(1,1,mem.byteLength-7),WebAssembly.RuntimeError)
  assert.throws(()=>w.small(1,0x7fffffff,0),WebAssembly.RuntimeError)
  assert.throws(()=>w.wide(1n,1,-1),WebAssembly.RuntimeError)
  const deliver = batchI32(w.scan,w.memory,0,31)
  let total = 0, x = seed
  const result = deliver(seed,10000,(view,n)=>{
    for (let i=0;i<n;i++) assert.equal(view[i],x=step(x))
    total += n
  })
  assert.equal(result,x)
  assert.equal(total,10000)
  console.log(name,'passed affine scans, packed folds, records, profile and batched FFI')
}
