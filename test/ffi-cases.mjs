import { batchI32, connect, readUtf8, writeUtf8 } from '../js/bridge.mjs'

export async function exercise(assert, bytes, abi) {
  const module = await WebAssembly.compile(bytes)
  const hosts = {
    bias: 1,
    pair(n) { return [n, BigInt(n) + 1n] },
    callback(n) { return api.double(n) + this.bias },
    transform(n) { return n - 1n },
    identity(value) { return value },
    consume(ptr, len) { received = readUtf8(memory, ptr, len) }
  }
  let received
  const { api, instance } = await connect(bytes, abi, { host: hosts })
  const { memory } = instance.exports
  assert.equal(api.callJS(20), 41)
  const [small, wide] = api.pair(41)
  assert.equal(small, 41)
  assert.equal(wide, 42n)
  const invalidPair = (await connect(module, abi, { host: { ...hosts, pair: n => [n] } })).api
  assert.throws(() => invalidPair.pair(0), /result count mismatch/)
  assert.equal(api.double(2147483647), -2)
  assert.equal(api.wide(9007199254740995n), 9007199254740994n)
  assert.equal(api.wide(9223372036854775807n), 9223372036854775806n)
  assert.equal(api.round(1 / 3), Math.fround(1 / 3))
  assert.equal(api.float(-0), -0)
  assert.ok(Number.isNaN(api.float(NaN)))
  assert.equal(api.float(Infinity), Infinity)
  assert.equal(Object.getPrototypeOf(api), null)
  assert.equal(api.__proto__(), 42)
  assert.throws(() => api.__proto__(0), /arity/)
  assert.throws(() => api.string(0), /arity/)
  assert.throws(() => api.string(0, 1.5), /argument 1/)
  assert.throws(() => api.string(2 ** 31, 1), /argument 0/)
  assert.equal(api['λ"\0'](), 7)
  for (const value of [null, undefined, {}, Symbol('ref'), x => x, 1n, new Map()]) {
    assert.equal(api.identity(value), value)
  }
  const callback = api.identity(n => n + 2)
  assert.equal(callback(40), 42)
  const text = '\ufeffCanopy\0 — 日本語 🌱'
  const len = writeUtf8(memory, 32, text, 100)
  assert.equal(len, new TextEncoder().encode(text).length)
  assert.equal(readUtf8(memory, ...api.slice(32, len)), text)
  assert.equal(api.string(32, len), undefined)
  assert.equal(received, text)
  const old = memory.buffer
  assert.equal(api.grow(), 1)
  assert.notEqual(old, memory.buffer)
  assert.equal(readUtf8(memory, 32, len), text)
  assert.equal(writeUtf8(memory, 65536, '€', 3), 3)
  assert.equal(readUtf8(memory, 65536, 3), '€')
  assert.throws(() => writeUtf8(memory, 65536, '€', 2), RangeError)
  assert.equal(readUtf8(memory, 65536, 3), '€')
  assert.throws(() => readUtf8(memory, -1, 1), RangeError)
  assert.throws(() => api.string(131071, 2), RangeError)
  assert.throws(() => readUtf8(memory, 65536, 2), TypeError)
  assert.equal(readUtf8(memory, 65536, 3), '€')
  assert.equal(writeUtf8(memory, 65536, '🌱', 6), 4)
  assert.throws(() => writeUtf8(memory, 65536, 'x🌱', 4), RangeError)
  assert.equal(readUtf8(memory, 65536, 4), '🌱')
  assert.throws(() => api.wide(3), /i64/)
  assert.throws(() => api.wide(1n << 63n), /i64/)
  assert.throws(() => api.double(), /arity/)
  assert.throws(() => api.double(0, 1), /arity/)
  for (const value of ['3', 1.5, 2 ** 31, NaN, undefined]) {
    assert.throws(() => api.double(value), /i32/)
  }
  assert.throws(() => api.round('1.5'), /f32/)
  assert.throws(() => api.trap(), WebAssembly.RuntimeError)
  await assert.rejects(connect(module, abi), /Missing function/)
  await assert.rejects(connect(module, abi, {host: Object.create(hosts)}), /Missing function/)
  await assert.rejects(connect(module, abi, {host: {...hosts, callback: 0}}), /host.callback/)
  const poison = { valueOf() { throw Error('unexpected implicit coercion') } }
  assert.throws(() => api.double(poison), /argument 0 expected i32/)
  for (const invalid of [poison, 3n, NaN, 1.5, 2 ** 31, undefined]) {
    const badResult = await connect(module, abi, { host: { ...hosts, callback: () => invalid } })
    assert.throws(() => badResult.api.callJS(1), /callback result expected i32/)
  }
  const marker = new Error('host failure')
  const bad = (await connect(module, abi, {host: {
    ...hosts, callback() { throw marker }, transform() { return 7 }, consume() { return 2 }
  }})).api
  assert.throws(() => bad.callJS(1), e => e === marker)
  assert.throws(() => bad.wide(1n), /result expected i64/)
  assert.throws(() => bad.string(1, 2), /expected void/)
  const asyncHost = (await connect(module, abi, {host: {...hosts, callback: async () => 1}})).api
  assert.throws(() => asyncHost.callJS(0), /result expected i32/)
  assert.equal(api.callJS(21), 43)

  const scratch = new WebAssembly.Memory({initial:1})
  const deliver = batchI32((x, n, p) => {
    const out = new Int32Array(scratch.buffer, p, n)
    for (let i=0; i<n; i++) out[i] = ++x
    return x
  }, scratch, 8, 3)
  let previous, chunks = 0
  assert.equal(deliver(0, 7, (data,n) => {
    assert.equal(n, chunks === 2 ? 1 : 3)
    assert.equal(data[0], chunks * 3 + 1)
    if (chunks === 1) {
      assert.equal(data, previous)
      scratch.grow(1)
    }
    if (chunks === 2) assert.notEqual(data, previous)
    previous = data
    chunks++
  }), 7)
  assert.equal(chunks, 3)
  assert.throws(() => deliver(0, 3, () => deliver(0, 1, () => {})), /Reentrant/)
  assert.throws(() => deliver(0, 2, () => Promise.resolve()), /synchronous/)
  assert.throws(() => deliver(0, 2, () => { throw marker }), e => e === marker)
  assert.equal(deliver(10, 4, () => {}), 14)
  assert.equal(deliver(10, -1, () => { throw marker }), 10)
  assert.throws(() => batchI32(api.double, scratch, 3, 10), RangeError)
  assert.throws(() => batchI32(api.double, scratch, 0, 0), RangeError)
}
