// Isolate batching from the two call optimizations. Each implementation
// reports every state to the same JS callback, in the same order.
const fs = require('node:fs')

async function measure(modules) {
  let count, hash
  function report(n) {
    ++count
    hash = (Math.imul(hash, 31) + n) | 0
  }
  async function load(bytes) {
    const { instance } = await WebAssembly.instantiate(Uint8Array.from(bytes), { host: { report } })
    return instance.exports
  }
  const { run } = await load(modules.single)
  const { batch: tail } = await load(modules.tail)
  const { batch: loop } = await load(modules.loop)
  const { batch: inline } = await load(modules.inline)
  function jsUpdate(x) {
    const offset = 10
    const add = y => (offset + y) | 0
    let list = { head: add(x), tail: { head: 2, tail: null } }
    let sum = 0
    while (list !== null) {
      sum = (sum + list.head) | 0
      list = list.tail
    }
    report(sum)
    return sum
  }
  function js(x, n) {
    for (let i = 0; i < n; i++) x = jsUpdate(x)
    return x
  }
  function single(x, n) {
    for (let i = 0; i < n; i++) x = run(x)
    return x
  }
  // Also compare against JS given the same algebraic simplification.
  function simplified(x, n) {
    for (let i = 0; i < n; i++) {
      x = (x + 12) | 0
      report(x)
    }
    return x
  }
  const jobs = { js, simplified, single, tail, loop, inline }
  const keys = Object.keys(jobs)
  const times = Object.fromEntries(keys.map(k => [k, []]))
  const n = 1000000
  for (let r = -6; r < 18; r++) {
    let expected
    for (let j = 0; j < keys.length; j++) {
      const key = keys[(r + j + keys.length) % keys.length]
      const fn = jobs[key]
      const seed = (2147483640 + r) | 0
      count = hash = 0
      const start = performance.now()
      const x = fn(seed, n)
      const elapsed = performance.now() - start
      if (count !== n || x !== ((seed + n * 12) | 0) || (j && hash !== expected)) {
        throw Error(key + ' update or callback mismatch')
      }
      expected = hash
      if (r >= 0) times[key].push(elapsed)
    }
  }
  return times
}

// This separate API has no synchronous reports. Compare identical writes
// to the same shared view and check every element outside the timing.
async function buffered({bytes, simd}) {
  const { instance } = await WebAssembly.instantiate(Uint8Array.from(bytes))
  const { memory, scan } = instance.exports
  const { instance: vector } = await WebAssembly.instantiate(Uint8Array.from(simd))
  const vectorScan = vector.exports.scan
  const n = 1000000
  const data = new Int32Array(memory.buffer, 0, n)
  const lanes = new Int32Array(vector.exports.memory.buffer, 0, n)
  const owned = new Int32Array(n)
  function js(x, count, output) {
    for (let i = 0; i < count; i++) {
      x = (x + 12) | 0
      output[i] = x
    }
    return x
  }
  const times = { js: [], owned: [], scan: [], vector: [] }
  const keys = Object.keys(times)
  for (let r = -8; r < 20; r++) {
    for (let j = 0; j < keys.length; j++) {
      const key = keys[(r + j + 8) % keys.length]
      const output = key === 'owned' ? owned : key === 'vector' ? lanes : data
      const seed = (2147483640 + r) | 0
      output.fill(0)
      let x = seed
      const start = performance.now()
      if (key === 'vector') {
        for (let i = 0; i < 8; i++) x = vectorScan(x, n, 0)
      } else if (key === 'scan') {
        for (let i = 0; i < 8; i++) x = scan(x, n, 0)
      } else {
        for (let i = 0; i < 8; i++) x = js(x, n, output)
      }
      const elapsed = performance.now() - start
      if (x !== ((seed + n * 96) | 0)) throw Error('final state mismatch')
      for (let i = 0; i < n; i++) {
        if (output[i] !== ((seed + (7 * n + i + 1) * 12) | 0)) throw Error('buffer mismatch')
      }
      if (r >= 0) times[key].push(elapsed / 8)
    }
  }
  return times
}

async function main() {
  const modules = {}
  for (const key of ['single', 'tail', 'loop', 'inline']) {
    const path = key === 'single' ? 'canopy.wasm' : 'canopy-' + key + '.wasm'
    modules[key] = Array.from(fs.readFileSync(path))
  }
  const useBuffer = process.argv.includes('--buffer')
  const bench = useBuffer ? buffered : measure
  const input = useBuffer ? {
    bytes: Array.from(fs.readFileSync('canopy-scan.wasm')),
    simd: Array.from(fs.readFileSync('canopy-vector.wasm'))
  } : modules
  const results = { ['Node ' + process.version]: await bench(input) }
  if (!process.env.NODE_ONLY) {
    const { chromium, firefox } = require('playwright')
    for (const engine of [chromium, firefox]) {
      if (engine === firefox) {
        await require('./firefox.cjs').measureFirefox(results, bench, input)
        continue
      }
      const opts = { headless: true }
      if (engine === chromium && process.env.CHROMIUM_PATH) opts.executablePath = process.env.CHROMIUM_PATH
      const browser = await engine.launch(opts)
      try {
        const page = await browser.newPage()
        results[engine.name() + ' ' + browser.version()] = await page.evaluate(bench, input)
      } finally { await browser.close() }
    }
  }
  console.log(JSON.stringify(results, null, 2))
}
main().catch(e => { console.error(e); process.exitCode = 1 })
