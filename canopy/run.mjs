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
