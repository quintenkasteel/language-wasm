// Run from the repository root after building the fixture.
const fs = require('node:fs')
const { chromium, firefox } = require('playwright')

async function measure({ binary, abi, bridge, packed, canopy, baseline, dot, previousBridge }) {
  const { connect } = await import(bridge)
  const bytes = Uint8Array.from(binary)
  const compiled = new WebAssembly.Module(bytes)
  const { api, instance } = await connect(compiled, abi)
  const w = instance.exports
  const data = new Float64Array(w.memory.buffer)
  for (let i = 0; i < data.length; i++) data[i] = ((i * 13) % 147) / 147
  function step(x) { return (Math.imul(x, 1664525) + 1013904223) | 0 }
  function run(x, n) {
    while (n > 0) { x = (Math.imul(x, 1664525) + 1013904223) | 0; n-- }
    return x
  }
  function squares(n) {
    let sum = 0
    while (n > 0) { const x = data[--n]; sum += x * x }
    return sum
  }
  const clock = () => performance.now()
  const median = xs => xs.slice().sort((x,y) => x-y)[xs.length >> 1]
  function compare(a, b, warm = 5, reps = 15) {
    const times = [[], []]
    const results = [0,0]
    for (let r = 0; r < warm + reps; r++) {
      for (const k of (r % 2 ? [0,1] : [1,0])) {
        const f = k ? b : a
        const start = clock()
        results[k] = f(r + 7)
        const elapsed = clock() - start
        if (r >= warm) times[k].push(elapsed)
      }
      if (!Object.is(results[0], results[1])) throw Error('different outputs: ' + results)
    }
    const [js,wasm] = times.map(median)
    return {js, wasm, ratio: js / wasm, samples:times}
  }
  // Trigger call-count based tiering as well as loop hotness.
  for (let i = 0; i < 20000; i++) {
    if (w.run0000(i, 50) !== run(i, 50) || w.squares(64) !== squares(64) ||
        api.step(i) !== step(i)) throw Error('warmup mismatch')
  }
  const results = {}
  results.int4M = compare(x => run(x,4000000), x => w.run0000(x,4000000))
  results.floats8M = compare(x => {
    let sum = 0
    for (let j = 0; j < 16; j++) sum += squares(data.length - x - j)
    return sum
  }, x => {
    let sum = 0
    for (let j = 0; j < 16; j++) sum += w.squares(data.length - x - j)
    return sum
  })
  results.calls2M = compare(x => {
    for (let i = 0; i < 2000000; i++) x = step(x)
    return x
  }, x => {
    for (let i = 0; i < 2000000; i++) x = w.step(x)
    return x
  })
  results.checked2M = compare(x => {
    for (let i = 0; i < 2000000; i++) x = step(x)
    return x
  }, x => {
    for (let i = 0; i < 2000000; i++) x = api.step(x)
    return x
  })
  if (previousBridge) {
    const prev = await import(previousBridge)
    const previous = (await prev.connect(compiled, abi)).api
    results.previousChecked2M = compare(x => {
      for (let i = 0; i < 2000000; i++) x = step(x)
      return x
    }, x => {
      for (let i = 0; i < 2000000; i++) x = previous.step(x)
      return x
    })
  }
  // Same recurrence as checked2M, one checked call for the whole loop.
  results.batched2M = compare(x => {
    for (let i = 0; i < 2000000; i++) x = step(x)
    return x
  }, x => api.run0000(x, 2000000))
  // Distinct export names discourage source-cache hits. Time creation and
  // first call separately from the warmed tasks. Exclude fixture preparation.
  const all = Uint8Array.from(packed)
  const sources = [], variants = []
  if (all.length !== bytes.length * 650) throw Error('bad startup variants')
  for (let i = 0; i < 650; i++) {
    const id = 'run' + String(i).padStart(4,'0')
    variants.push(all.subarray(i * bytes.length, (i + 1) * bytes.length))
    sources.push('const data=new Float64Array(524288);' + step.toString() + run.toString() +
      squares.toString() + ';return {step,squares,' + id + ':run,data}')
  }
  results.setup50 = compare(r => {
    let result = 0
    for (let i = (r-7)*50; i < (r-6)*50; i++) result ^= new Function(sources[i])().step(i)
    return result
  }, r => {
    let result = 0
    for (let i = (r-7)*50; i < (r-6)*50; i++) {
      result ^= new WebAssembly.Instance(new WebAssembly.Module(variants[i])).exports.step(i)
    }
    return result
  }, 2, 11)
  // Mirror canopy/Main.hs, including the callback and i32 wrapping.
  let reports = 0, count = 0
  function report(x) { reports = (reports + x) | 0; count++ }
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
  const guest = await WebAssembly.instantiate(Uint8Array.from(canopy), { host: { report } })
  const old = await WebAssembly.instantiate(Uint8Array.from(baseline), { host: { report } })
  const unoptimized = old.instance.exports.run
  const wasmUpdate = guest.instance.exports.run
  function updateBatch(update, x) {
    reports = 0
    count = 0
    let sum = 0
    for (let i = 0; i < 250000; i++) {
      x = update(x)
      sum = (sum + x) | 0
    }
    if (count !== 250000 || reports !== sum) throw Error('report mismatch')
    return sum
  }
  for (const x of [0, -12, 30, 2147483647]) {
    if (jsUpdate(x) !== wasmUpdate(x)) throw Error('update mismatch')
  }
  results.original250k = compare(x => updateBatch(jsUpdate, x), x => updateBatch(unoptimized, x))
  results.canopy250k = compare(x => updateBatch(jsUpdate, x), x => updateBatch(wasmUpdate, x))
  const dots = (await WebAssembly.instantiate(Uint8Array.from(dot))).instance.exports
  const left = new Int32Array(dots.memory.buffer, 0, 524288)
  const right = new Int32Array(dots.memory.buffer, left.byteLength, left.length)
  let seed = 97
  for (let i = 0; i < left.length; i++) {
    left[i] = seed = step(seed)
    right[i] = seed = step(seed)
  }
  function jsDot(n) {
    let acc = 0
    while (n > 0) {
      --n
      acc = (acc + Math.imul(left[n], right[n])) | 0
    }
    return acc
  }
  for (let i = 0; i < 20000; i++) {
    const n = i % 127
    if (jsDot(n) !== dots.scalar(n) || jsDot(n) !== dots.vector(n)) throw Error('dot mismatch')
  }
  function dotBatch(fn, x) {
    let result = 0
    for (let j = 0; j < 32; j++) result = (result + fn(left.length - x - j)) | 0
    return result
  }
  results.scalarDot = compare(x => dotBatch(jsDot, x), x => dotBatch(dots.scalar, x))
  results.simdDot = compare(x => dotBatch(jsDot, x), x => dotBatch(dots.vector, x))
  return results
}

async function main() {
  const binary = Array.from(fs.readFileSync('benchmark/kernels.wasm'))
  const abi = JSON.parse(fs.readFileSync('benchmark/abi.json'))
  const bridge = 'data:text/javascript;base64,' + fs.readFileSync('js/bridge.mjs').toString('base64')
  const packed = Array.from(fs.readFileSync('benchmark/variants.bin'))
  const canopy = Array.from(fs.readFileSync('canopy.wasm'))
  const baseline = Array.from(fs.readFileSync('canopy-baseline.wasm'))
  const dot = Array.from(fs.readFileSync('benchmark/dot.wasm'))
  const previousBridge = process.env.BASELINE_BRIDGE
    ? 'data:text/javascript;base64,' + fs.readFileSync(process.env.BASELINE_BRIDGE).toString('base64')
    : null
  const params = { binary, abi, bridge, packed, canopy, baseline, dot, previousBridge }
  const result = { ['Node ' + process.version]: await measure(params) }
  for (const engine of process.env.NODE_ONLY ? [] : [chromium, firefox]) {
    if (engine === firefox) {
      await require('./firefox.cjs').measureFirefox(result, measure, params)
      continue
    }
    const opts = {headless:true}
    if (engine === chromium && process.env.CHROMIUM_PATH) opts.executablePath = process.env.CHROMIUM_PATH
    const browser = await engine.launch(opts)
    try {
      const page = await browser.newPage()
      result[engine.name() + ' ' + browser.version()] = await page.evaluate(measure,params)
    } finally { await browser.close() }
  }
  console.log(JSON.stringify(result, null, 2))
}
main().catch(e => { console.error(e); process.exitCode = 1 })
