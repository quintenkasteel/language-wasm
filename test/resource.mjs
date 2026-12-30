import { strict as assert } from 'node:assert'
import { connect } from '../js/bridge.mjs'

const bytes = Uint8Array.from(JSON.parse(process.argv[2]))
const abi = JSON.parse(process.argv[3])
const memory = new WebAssembly.Memory({ initial: 1, maximum: 3 })
const { api } = await connect(bytes, abi, { host: { memory } })
assert.equal(api.size(), 1)
memory.grow(1)
assert.equal(api.size(), 2)
await assert.rejects(connect(bytes, abi), /Missing resource/)
await assert.rejects(connect(bytes, abi, { host: { memory: {} } }), WebAssembly.LinkError)
