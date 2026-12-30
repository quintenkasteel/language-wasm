import { readFileSync } from 'node:fs'
import assert from 'node:assert/strict'

for (const path of ['canopy-baseline.wasm', 'canopy.wasm']) {
  const reports = []
  const { instance } = await WebAssembly.instantiate(readFileSync(path), {
    host: { report: n => reports.push(n) }
  })
  assert.deepEqual(Object.keys(instance.exports), ['run'])
  let x = 7
  const inputs = [30, -12, 0, 2147483647, -2147483648]
  for (let i = 0; i < 10000; i++) {
    x = (Math.imul(x, 1664525) + 1013904223) | 0
    inputs.push(x)
  }
  const expected = inputs.map(x => (x + 12) | 0)
  assert.deepEqual(inputs.map(x => instance.exports.run(x)), expected)
  assert.deepEqual(reports, expected)
}
console.log('Baseline and specialized closure, recursive list and callback passed')

for (const variant of ['tail', 'loop', 'inline']) {
  const reports = []
  let failAt = -1
  const stop = new Error('stop')
  const { instance } = await WebAssembly.instantiate(readFileSync('canopy-' + variant + '.wasm'), {
    host: { report(n) {
      reports.push(n)
      if (reports.length === failAt) throw stop
    } }
  })
  const { batch } = instance.exports
  for (const n of [-1, 0, 1, 2, 100000]) {
    const seed = 2147483640
    reports.length = 0
    const expected = Array.from({ length: Math.max(0, n) }, (_, i) => (seed + 12 * (i + 1)) | 0)
    assert.equal(batch(seed, n), expected.at(-1) ?? seed)
    assert.deepEqual(reports, expected)
  }
  reports.length = 0
  failAt = 3
  assert.throws(() => batch(0, 100), err => err === stop)
  assert.deepEqual(reports, [12, 24, 36])
  console.log(variant, 'preserved batch results, callback order and exception timing')
}

for (const variant of ['scan', 'vector']) {
  const { instance } = await WebAssembly.instantiate(readFileSync('canopy-' + variant + '.wasm'))
  const { scan, memory } = instance.exports
  const data = new Int32Array(memory.buffer)
  data.fill(-1)
  assert.equal(scan(7, 0, -1), 7)
  assert.equal(scan(7, -1, 0), 7)
  for (const [n, ptr] of [[2, data.byteLength - 4], [1, -2], [0x40000000, 0]]) {
    assert.throws(() => scan(0, n, ptr), WebAssembly.RuntimeError)
  }
  assert.ok(data.every(x => x === -1))
  assert.equal(scan(0, 1, data.byteLength - 4), 12)
  assert.equal(data.at(-1), 12)
  const seed = 2147483640
  assert.equal(scan(seed, 1000000, 4), (seed + 12000000) | 0)
  assert.equal(data[0], -1)
  for (let i = 1; i <= 1000000; i++) assert.equal(data[i], (seed + 12 * i) | 0)
  assert.equal(data[1000001], -1)
  const bytes = new Uint8Array(memory.buffer, 0, 256)
  const view = new DataView(memory.buffer)
  for (const x of [2147483647, -2147483648, -1, 0]) {
    for (let n = 0; n <= 33; ++n) {
      for (const ptr of [1, 2, 4, 16]) {
        bytes.fill(0x55)
        assert.equal(scan(x, n, ptr), (x + 12 * n) | 0)
        for (let i = 0; i < n; ++i) {
          assert.equal(view.getInt32(ptr + i * 4, true), (x + 12 * (i + 1)) | 0)
        }
        assert.equal(bytes[ptr - 1], 0x55)
        assert.equal(bytes[ptr + 4 * n], 0x55)
      }
    }
  }
  assert.throws(() => scan(0, 4, data.byteLength - 15), WebAssembly.RuntimeError)
  assert.equal(scan(0, 4, data.byteLength - 16), 48)
  assert.deepEqual([...data.slice(-4)], [12, 24, 36, 48])
  console.log(variant, 'preserved all states, tails, unaligned writes and bounds')
}
