// Diagnostic only. No preferences are changed in an existing browser.
const { readFileSync } = require('node:fs')
const { firefox, chromium } = require('playwright')
const { runFirefox } = require('./firefox.cjs')

async function measure(files) {
  const load = async b => (await WebAssembly.instantiate(Uint8Array.from(b))).instance.exports
  const scalar = await load(files.scalar)
  const simd = await load(files.simd)
  const dot = await load(files.dot)
  const n = 1000000
  const shared = new Int32Array(scalar.memory.buffer, 0, n)
  const vector = new Int32Array(simd.memory.buffer, 0, n)
  const owned = new Int32Array(n)
  const m = 524288
  const a = new Int32Array(dot.memory.buffer, 0, m)
  const b = new Int32Array(dot.memory.buffer, 4*m, m)
  for (let i=0; i<m; i++) {
    a[i] = Math.imul(i, 1664525) + 1013904223
    b[i] = Math.imul(i, 22695477) + 1
  }
  function jsScan(x, size, out) {
    for (let i=0; i<size; i++) out[i] = x = (x + 12) | 0
    return x
  }
  function jsDot(size) {
    let result = 0
    for (let i=0; i<size; i++) result = (result + Math.imul(a[i], b[i])) | 0
    return result
  }
  const tests = {
    js: x => jsScan(x, n, owned),
    shared: x => jsScan(x, n, shared),
    scalar: x => scalar.scan(x, n, 0),
    simd: x => simd.scan(x, n, 0),
    jsDot: x => jsDot(m - (x & 7)),
    scalarDot: x => dot.scalar(m - (x & 7)),
    simdDot: x => dot.vector(m - (x & 7))
  }
  const outputs = { js: owned, shared, scalar: shared, simd: vector }
  const keys = Object.keys(tests)
  const times = Object.fromEntries(keys.map(k => [k, []]))
  const expected = Array.from({length:8}, (_,i) => jsDot(m-i))
  // Give the browser time to finish startup and compile hot functions.
  for (let i=0; i<20000; i++) {
    const size = i%64
    scalar.scan(i,size,0)
    simd.scan(i,size,0)
    jsScan(i,size,owned)
    dot.scalar(size)
    dot.vector(size)
  }
  await new Promise(resolve => setTimeout(resolve,500))
  for (let r=-7; r<14; r++) {
    for (let j=0; j<keys.length; j++) {
      const k = keys[(r+j+7)%keys.length]
      const fn = tests[k]
      const out = outputs[k]
      if (out) out.fill(0)
      const reps = out ? 8 : 16
      const seed = (2147483640+r)|0
      let sum = 0
      const start = performance.now()
      for (let i=0; i<reps; i++) sum = (sum + fn((seed+i)|0))|0
      const elapsed = (performance.now()-start)/reps
      let check = 0
      for (let i=0; i<reps; i++) check = (check + (out ? seed+i+12*n : expected[(seed+i)&7]))|0
      if (check !== sum) throw Error(k+' checksum mismatch')
      if (out) {
        for (let i=0; i<n; i++) {
          if (out[i] !== ((seed+reps-1+12*(i+1))|0)) throw Error(k+' buffer mismatch')
        }
      }
      if (r >= 0) times[k].push(elapsed)
    }
  }
  return times
}

async function main() {
  const bytes = p => Array.from(readFileSync(p))
  const files = {scalar:bytes('canopy-scan.wasm'), simd:bytes('canopy-vector.wasm'), dot:bytes('benchmark/dot.wasm')}
  const stock = process.env.FIREFOX_PATH
  const modes = process.argv.slice(2)
  if (!modes.length) throw Error('Supply one or more modes: stock, packaged, playwright, baseline, optimized, packaged-optimized, chromium, node')
  for (const mode of modes) {
    let data
    if (mode === 'node') {
      data = {userAgent:process.version,result:await measure(files)}
    } else if (mode === 'chromium') {
      const browser = await chromium.launch({executablePath:process.env.CHROMIUM_PATH})
      try {
        const page = await browser.newPage()
        data = {userAgent:browser.version(),result:await page.evaluate(measure,files)}
      } finally { await browser.close() }
    } else {
      const bundled = ['packaged','packaged-optimized','playwright'].includes(mode)
      if (!bundled && !stock) throw Error('Set FIREFOX_PATH to a stock Firefox binary')
      const pref = {stock:'direct',packaged:'direct','packaged-optimized':'optimized'}[mode] || mode
      try {
        data = await runFirefox(measure,files,pref,bundled ? firefox.executablePath() : stock)
      } catch (e) {
        if (mode !== 'packaged-optimized' || !e.message.includes('no WebAssembly compiler available')) throw e
        data = {error:e.message}
      }
    }
    console.log(JSON.stringify({mode,...data}))
  }
}
main().catch(e=>{console.error(e);process.exitCode=1})
