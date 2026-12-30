import assert from 'node:assert/strict'

const bytes = Uint8Array.from(JSON.parse(process.argv[2]))
const delta = Number(process.argv[3])
const { instance } = await WebAssembly.instantiate(bytes)
const { scan, memory } = instance.exports
const view = new DataView(memory.buffer)
let seed = -2147483648
for (let n = 0; n <= 129; n++) {
  const offset = n % 17
  seed = (Math.imul(seed, 1664525) + 1013904223) | 0
  const result = scan(seed, n, offset)
  let x = seed
  for (let i = 0; i < n; i++) {
    x = (x + delta) | 0
    assert.equal(view.getInt32(offset + 4*i, true), x)
  }
  assert.equal(result, x)
}
