const { chromium, firefox } = require('playwright')
const { readFileSync } = require('node:fs')

async function test(engine, bytes, abi) {
  const opts = { headless: true }
  if (engine === chromium && process.env.CHROMIUM_PATH) opts.executablePath = process.env.CHROMIUM_PATH
  const browser = await engine.launch(opts)
  try {
    const page = await browser.newPage()
    // Serve only the fixture and the real ESM files from an isolated origin.
    const files = new Map([
      ['/', ['text/html', '<!doctype html><meta charset="utf-8">']],
      ['/ffi.wasm', ['application/wasm', bytes]],
      ['/js/bridge.mjs', ['text/javascript', readFileSync('js/bridge.mjs')]],
      ['/test/ffi-cases.mjs', ['text/javascript', readFileSync('test/ffi-cases.mjs')]]
    ])
    await page.route('**/*', route => {
      const url = new URL(route.request().url())
      const file = files.get(url.pathname)
      if (url.origin !== 'https://canopy.test' || !file) return route.abort()
      return route.fulfill({ contentType: file[0], body: file[1] })
    })
    await page.goto('https://canopy.test/')
    await page.evaluate(async abi => {
      const { exercise } = await import('/test/ffi-cases.mjs')
      function ok(value) { if (!value) throw new Error('assertion failed') }
      function expected(error, pattern) {
        if (pattern instanceof RegExp) return pattern.test(error.message)
        return pattern === TypeError || pattern === RangeError || pattern === WebAssembly.RuntimeError
          ? error instanceof pattern : pattern(error)
      }
      const assert = {
        ok,
        equal: (a, b) => ok(Object.is(a, b)),
        notEqual: (a, b) => ok(!Object.is(a, b)),
        throws(fn, pattern) {
          try { fn() } catch (e) { if (expected(e, pattern)) return; throw e }
          throw new Error('expected exception')
        },
        async rejects(promise, pattern) {
          try { await promise } catch (e) { if (expected(e, pattern)) return; throw e }
          throw new Error('expected rejection')
        }
      }
      const bytes = await (await fetch('/ffi.wasm')).arrayBuffer()
      await exercise(assert, bytes, abi)
      const { connect } = await import("/js/bridge.mjs")
      const button = document.createElement("button")
      document.body.appendChild(button)
      const { api } = await connect(bytes, abi, { host: {
        pair: n => [n, BigInt(n)], callback: n => n + 1, transform: n => n, consume() {},
        identity: element => { element.textContent = "Clicked"; return element }
      } })
      button.addEventListener("click", event => api.identity(event.currentTarget))
      button.click()
      ok(button.textContent === "Clicked" && api.identity(button) === button)
      const compiled = await WebAssembly.compileStreaming(fetch('/ffi.wasm'))
      ok(compiled instanceof WebAssembly.Module)
    }, abi)
    console.log(engine.name(), browser.version(), 'JS FFI checks passed')
  } finally {
    await browser.close()
  }
}

async function main() {
  const bytes = Buffer.from(JSON.parse(process.argv[2]))
  const abi = JSON.parse(process.argv[3])
  for (const engine of [firefox, chromium]) await test(engine, bytes, abi)
}
main().catch(error => { console.error(error); process.exitCode = 1 })
