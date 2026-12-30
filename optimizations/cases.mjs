import { batchI32, connect } from '../js/bridge.mjs'

const step = x => (Math.imul(x,1664525) + 1013904223) | 0
const mix = x => {
  for (let i=0; i<4; i++) x = Math.imul(x,31) ^ 19
  return x
}
const wrap = n => BigInt.asIntN(64,n)
export async function exercise(assert, name, bytes) {
  const {instance:{exports:w}} = await WebAssembly.instantiate(bytes)
  const {api} = await connect(bytes, {imports:[],exports:[
    ['summarize',['i32','i32','i32'],['i32']], ['advance',['i32','i32'],['i32']]
  ]})
  assert.throws(()=>api.summarize(0,0),/arity/)
  assert.throws(()=>api.summarize(1,2,3n),/argument 2/)
  assert.throws(()=>api.advance(0,2147483648),/argument 1/)
  assert.equal(api.summarize(1,-1,99),99)
  const mem = new DataView(w.memory.buffer)
  let seed = 0x7fffffff
  for (let n=0; n<=257; n++) {
    seed = step(seed)
    assert.equal(w.apply(seed),mix(seed))
    assert.equal(w.rare(seed),mix(seed))
    assert.equal(w.project(seed),seed)
    assert.equal(w.repeat(seed,2),mix(mix(seed)))
    let digest = seed
    for (let i=1;i<=n;i++) digest = (Math.imul(digest,31)+seed+12*i)|0
    assert.equal(api.summarize(seed,n,seed),digest)
    const p = n % 17
    for (const [advance,fn] of [[w.advance,step],[w.advanceEven,v=>(-4*v-7)|0],
                                 [w.advanceZero,()=>-2147483648],[w.advanceAdd,v=>(v+12)|0]]) {
      let expected = seed
      for (let i=0;i<n;i++) expected = fn(expected)
      assert.equal(advance(seed,n),expected)
      assert.equal(advance(seed,-2147483648),seed)
    }
    for (const [scan,f] of [[w.scan,step],[w.negative,x=> (-4*x-7)|0],[w.constant,()=>-2147483648]]) {
      let x = seed
      const result = scan(x,n,p)
      for (let i=0; i<n; i++) assert.equal(mem.getInt32(p+4*i,true), x = f(x))
      assert.equal(result,x)
    }
    let sum = seed, product = seed, field = 1, wide = BigInt(seed), xor = 0n
    let x = seed, xor32 = seed, product64 = 1n
    for (let i=0; i<2*n; i++) {
      x = i%5 === 0 ? 3 : step(x)
      mem.setInt32(p+4*i,x,true)
      const y = (Math.imul(3,x)+7)|0
      if (y>0 && (y&65535)<50000) {
        if (i<n) sum = (sum+(y&65535))|0
        if (i%2) field = (field+(y&65535))|0
      }
      if (i<n && x>0) xor32 ^= x+15
      if (i<n && x===3) product = Math.imul(product,3)
    }
    assert.equal(w.smallV(seed,n,p),sum)
    assert.equal(w.productV(seed,n,p),product)
    assert.equal(w.xor32(seed,n,p),xor32)
    assert.equal(w.small(seed,n,p),sum)
    assert.equal(w.field(1,n,p),field)
    assert.equal(w.product(seed,n,p),product)
    for (let i=0; i<n; i++) {
      const v = mem.getBigInt64(p+8*i,true)
      xor ^= v
      if (v<0n) product64 = wrap(product64*((v&255n)+1n))
      const y = wrap(v*3n+7n)
      if (y>0n && (y&65535n)<50000n) wide = wrap(wide+(y&65535n))
    }
    assert.equal(w.wideV(BigInt(seed),n,p),wide)
    assert.equal(w.xorV(0n,n,p),xor)
    assert.equal(w.product64(1n,n,p),product64)
    assert.equal(w.wide(BigInt(seed),n,p),wide)
    assert.equal(w.xor(0n,n,p),xor)
  }
  if (name!=='plain') {
    // Independent BigInt geometric sum for a large count via composition.
    let x = 777n, mul = 1664525n, add = 1013904223n
    for (let i=0;i<31;i++) {
      x = BigInt.asIntN(32,x*mul+add)
      add = BigInt.asIntN(32,add*(mul+1n))
      mul = BigInt.asIntN(32,mul*mul)
    }
    assert.equal(w.advance(777,2147483647),Number(x))
    assert.equal(w.advanceAdd(777,2147483647),(777+12*2147483647)|0)
    assert.equal(w.advanceZero(777,2147483647),-2147483648)
  }
  for (let n=0;n<10;n++) {
    const end = mem.byteLength - 4*n
    assert.equal(w.smallV(0,n,end),w.small(0,n,end))
    if (n) assert.throws(()=>w.smallV(0,n,end+1),WebAssembly.RuntimeError)
  }
  assert.equal(w.wideV(99n,0,-1),99n)
  assert.throws(()=>w.wideV(0n,0x7fffffff,0),WebAssembly.RuntimeError)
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
