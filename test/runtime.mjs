import assert from 'node:assert/strict'
import { execFileSync } from 'node:child_process'
import { mkdtempSync, writeFileSync, readFileSync, rmSync } from 'node:fs'
import { tmpdir } from 'node:os'
import { join } from 'node:path'

const dir = mkdtempSync(join(tmpdir(), 'language-wasm-'))
try {
  const wat = join(dir, 'module.wat')
  const wasm = join(dir, 'module.wasm')
  const bytes = Buffer.from(JSON.parse(process.argv[3]))
  writeFileSync(wat, process.argv[2])
  if (["gc","simd"].includes(process.argv[4])) {
    const { instance } = await WebAssembly.instantiate(bytes)
    if (process.argv[4] === "simd") {
      assert.equal(instance.exports.lane(), 42)
    } else {
      assert.equal(instance.exports.apply(), 42)
      assert.equal(instance.exports.tail(), 42)
      assert.equal(instance.exports.tailRef(), 42)
      assert.equal(instance.exports.first(), 42)
      assert.equal(instance.exports.get(), 42)
      assert.equal(instance.exports.size(), 3)
    }
    if (process.env.WASM_TOOLS === "1") {
      execFileSync("wasm-tools", ["parse", wat, "-o", wasm])
      execFileSync("wasm-tools", ["validate", wasm])
      assert.deepEqual(readFileSync(wasm), bytes)
    }
  } else {
    execFileSync('wat2wasm', [wat, '-o', wasm])
    execFileSync('wasm-validate', [wasm])
    const assembled = readFileSync(wasm)
    assert.deepEqual(bytes, assembled)
    for (const binary of [bytes, assembled]) {
      const { instance } = await WebAssembly.instantiate(binary, {
        host: { mix: (a, b) => BigInt(a) + b }
      })
      const f = instance.exports
      if (process.argv[4] === "resources") {
        assert.equal(f.read(), 257)
        assert.equal(f.state.value, 2)
        assert.equal(f.table.get(0)(40), 42)
        assert.equal(new Uint8Array(f.mem.buffer)[4], 255)
        continue
      }
      assert.equal(f.mix(100), 35n)
      assert.equal(f.set(), 42)
      assert.equal(f['λ"\\\0'](), -2147483648)
      assert.equal(f.max(), 2147483647)
      assert.equal(f.big(), -(2n ** 63n))
      assert.equal(f.last(), 149)
      assert.equal(f.sumTo(100), 5050)
      assert.equal(f.choose(0), 5)
      assert.equal(f.choose(1), 9)
      assert.equal(f.switch(), 99)
      assert.ok(Number.isNaN(f.nan()))
      assert.ok(Object.is(f.negZero(), -0))
      for (let i = 0; i < 150; i++) assert.equal(f['f' + i](), i)
      for (const key of Object.keys(f).filter(k => /^-?\d+$/.test(k))) {
        assert.equal(f[key](), BigInt(key))
      }
      for (let i = -500; i <= 500; i++) {
        const n = Math.imul(i, 123456789)
        assert.equal(f.arith(n), Math.imul(n - 2, 7))
      }
    }
  }
} finally {
  rmSync(dir, { recursive: true, force: true })
}
