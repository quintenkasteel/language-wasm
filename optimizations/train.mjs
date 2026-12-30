import assert from 'node:assert/strict'
import { readFileSync } from 'node:fs'
const { instance: {exports: api} } = await WebAssembly.instantiate(readFileSync('opt-profile.wasm'))
api.repeat(123, 10000)
api.rare(7)
assert.equal(api['profile:mix'].value, 10000n)
assert.equal(api['profile:repeat'].value, 10001n)
assert.equal(api['profile:cold'].value, 1n)
for (const [k,v] of Object.entries(api)) {
  if (k.startsWith('profile:')) console.log(k.slice(8), v.value.toString())
}
