import { readFileSync } from 'node:fs'
import assert from 'node:assert/strict'

const bytes = readFileSync('canopy.wasm')
const reports = []
const { instance } = await WebAssembly.instantiate(bytes, {
  host: { report: n => reports.push(n) }
})
assert.deepEqual(Object.keys(instance.exports), ['run'])
assert.equal(instance.exports.run(30), 42)
assert.equal(instance.exports.run(-12), 0)
assert.deepEqual(reports, [42, 0])
console.log('Closure, recursive list, tail call and host report passed')
