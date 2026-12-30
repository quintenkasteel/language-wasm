import assert from 'node:assert/strict'
import { exercise } from './ffi-cases.mjs'

const bytes = Buffer.from(JSON.parse(process.argv[2]))
const abi = JSON.parse(process.argv[3])
await exercise(assert, bytes, abi)
console.log('JS FFI: imports, exports, references, UTF-8, growth, reentry and failure cases passed')
