// The compiler supplies the manifest and its matching module together.
// This adapter checks JS values before implicit WebAssembly coercions.
function check(type, value, where) {
  switch (type) {
    case 'i32':
      if (Number.isInteger(value) && value >= -2147483648 && value <= 2147483647) return
      break
    case 'i64':
      if (typeof value === 'bigint' && BigInt.asIntN(64, value) === value) return
      break
    case 'f32':
    case 'f64':
      if (typeof value === 'number') return
      break
    case 'externref': return
  }
  throw new TypeError(where + ' expected ' + type)
}

function wrap(fn, receiver, label, params, results) {
  if (typeof fn !== 'function') throw new TypeError('Missing function ' + label)
  // Select once when linking. Keep the receiver, arity and both range
  // checks even for the common single-argument integer ABI.
  if (params.length === 1 && params[0] === 'i32' &&
      results.length === 1 && results[0] === 'i32') {
    const invoke = receiver === undefined ? fn : Function.prototype.bind.call(fn, receiver)
    return function checkedI32(x) {
      if (arguments.length !== 1) throw new TypeError(label + ' arity mismatch')
      if (typeof x !== 'number' || (x | 0) !== x) throw new TypeError(label + ' argument 0 expected i32')
      const result = invoke(x)
      if (typeof result !== 'number' || (result | 0) !== result) throw new TypeError(label + ' result expected i32')
      return result
    }
  }
  return (...args) => {
    if (args.length !== params.length) throw new TypeError(label + ' arity mismatch')
    params.forEach((type, i) => check(type, args[i], label + ' argument ' + i))
    const result = Reflect.apply(fn, receiver, args)
    if (results.length === 0) {
      if (result !== undefined) throw new TypeError(label + ' expected void')
    } else if (results.length === 1) {
      check(results[0], result, label + ' result')
    } else {
      if (!Array.isArray(result) || result.length !== results.length) {
        throw new TypeError(label + ' result count mismatch')
      }
      results.forEach((type, i) => check(type, result[i], label + ' result ' + i))
    }
    return result
  }
}

export async function connect(bytes, abi, hosts = {}) {
  const imports = Object.create(null)
  for (const [module, key] of abi.resources ?? []) {
    const host = Object.hasOwn(hosts, module) ? hosts[module] : undefined
    if (host == null || !Object.hasOwn(host, key)) throw new TypeError('Missing resource ' + module + '.' + key)
    imports[module] ??= Object.create(null)
    imports[module][key] = host[key]
  }
  for (const [module, key, params, results] of abi.imports) {
    const host = Object.hasOwn(hosts, module) ? hosts[module] : undefined
    const fn = host != null && Object.hasOwn(host, key) ? host[key] : undefined
    imports[module] ??= Object.create(null)
    imports[module][key] = wrap(fn, host, module + '.' + key, params, results)
  }
  const compiled = bytes instanceof WebAssembly.Module ? bytes : await WebAssembly.compile(bytes)
  const instance = await WebAssembly.instantiate(compiled, imports)
  const api = Object.create(null)
  for (const [name, params, results] of abi.exports) {
    api[name] = wrap(instance.exports[name], undefined, name, params, results)
  }
  return { api: Object.freeze(api), instance }
}

function view(memory, ptr, length) {
  if (!Number.isSafeInteger(ptr) || !Number.isSafeInteger(length) ||
      ptr < 0 || length < 0 || length > memory.buffer.byteLength - ptr) {
    throw new RangeError('Wasm memory range')
  }
  // An old ArrayBuffer can be detached after memory.grow.
  return new Uint8Array(memory.buffer, ptr, length)
}

export function readUtf8(memory, ptr, length) {
  return new TextDecoder('utf-8', { fatal: true, ignoreBOM: true }).decode(view(memory, ptr, length))
}

export function writeUtf8(memory, ptr, text, capacity) {
  if (typeof text !== 'string') throw new TypeError('Expected string')
  const bytes = new TextEncoder().encode(text)
  const dest = view(memory, ptr, capacity)
  if (bytes.length > capacity) throw new RangeError('Insufficient string capacity')
  dest.set(bytes)
  return bytes.length
}

// Borrow a caller-reserved slice for synchronous batches. The same array
// is reused. Only [0, length) is current, copy it before retaining data.
export function batchI32(scan, memory, ptr, capacity) {
  if (typeof scan !== 'function' || !(memory instanceof WebAssembly.Memory))
    throw new TypeError('Expected scan and Wasm memory')
  if (!Number.isInteger(capacity) || capacity < 1 || capacity > 0x7fffffff ||
      !Number.isInteger(ptr) || ptr < 0 || ptr % 4 || ptr + capacity * 4 > memory.buffer.byteLength)
    throw new RangeError('Invalid i32 batch slice')
  if (new Uint8Array(new Uint32Array([1]).buffer)[0] !== 1)
    throw new TypeError('i32 batch views require little-endian memory')
  let buffer, data, busy = false
  function refresh() {
    if (buffer !== memory.buffer) {
      buffer = memory.buffer
      data = new Int32Array(buffer, ptr, capacity)
    }
  }
  return function deliver(state, count, consume) {
    check('i32', state, 'state')
    check('i32', count, 'count')
    if (typeof consume !== 'function') throw new TypeError('Expected batch consumer')
    if (busy) throw new Error('Reentrant batch')
    busy = true
    try {
      while (count > 0) {
        const length = Math.min(count, capacity)
        state = scan(state, length, ptr | 0)
        check('i32', state, 'scan result')
        refresh()
        const result = consume(data, length)
        if (typeof result?.then === 'function') throw new TypeError('Expected synchronous consumer')
        count -= length
      }
      return state
    } finally { busy = false }
  }
}
