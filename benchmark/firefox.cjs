// Serve one benchmark on loopback. Direct launches use disposable profiles
// without a debugger protocol. Only diagnostic modes set preferences.
const { firefox } = require('playwright')
const { createServer } = require('node:http')
const { spawn } = require('node:child_process')
const { mkdtempSync, rmSync, writeFileSync } = require('node:fs')
const { randomUUID } = require('node:crypto')
const { tmpdir } = require('node:os')
const { join } = require('node:path')
const { once } = require('node:events')

async function runFirefox(bench, input, mode = 'direct', executable = process.env.FIREFOX_PATH || firefox.executablePath()) {
  const path = '/' + randomUUID()
  const src = '(' + bench.toString() + ')(' + JSON.stringify(input).replaceAll('<', '\\u003c') + ')'
  const html = `<!doctype html><meta charset="utf-8"><script>
    Promise.resolve().then(() => ${src}).then(
      result => ({result, userAgent:navigator.userAgent}),
      error => ({error:String(error)})
    ).then(value => fetch(location.href, {method:'POST', body:JSON.stringify(value)}))
  </script>`
  let resolve, reject, browser, child, timer
  const done = new Promise((ok, fail) => {resolve = ok; reject = fail})
  const server = createServer((req,res) => {
    if (req.url !== path) return res.writeHead(404).end()
    if (req.method === 'GET') return res.writeHead(200, {'Content-Type':'text/html'}).end(html)
    if (req.method !== 'POST') return res.writeHead(405).end()
    let data = ''
    req.on('data', chunk => {data += chunk})
    req.on('end', () => {
      res.writeHead(204).end()
      try {
        const value = JSON.parse(data)
        if (value.error) reject(new Error(value.error))
        else resolve(value)
      } catch (e) {reject(e)}
    })
  })
  // Attach a handler during navigation in case the page fails immediately.
  done.catch(() => {})
  const profile = mkdtempSync(join(tmpdir(), 'language-wasm-'))
  try {
    server.listen(0, '127.0.0.1')
    await once(server,'listening')
    const url = 'http://127.0.0.1:' + server.address().port + path
    if (mode === 'playwright') {
      browser = await firefox.launch({headless:true})
      const page = await browser.newPage()
      await page.goto(url)
    } else {
      if (mode === 'optimized') {
        writeFileSync(join(profile,'user.js'), 'user_pref("javascript.options.wasm_baselinejit", false);\n')
      } else if (mode === 'baseline') {
        writeFileSync(join(profile,'user.js'), 'user_pref("javascript.options.wasm_optimizingjit", false);\n')
      } else if (mode !== 'direct') throw new Error('unknown mode ' + mode)
      child = spawn(executable, ['-no-remote','-headless','-profile',profile,url], {stdio:'ignore'})
      child.on('error', reject)
      child.on('exit', code => reject(new Error('Firefox exited early ' + code)))
    }
    timer = setTimeout(() => reject(new Error('Firefox benchmark timeout')), 120000)
    return await done
  } finally {
    clearTimeout(timer)
    server.close()
    if (browser) await browser.close()
    if (child && child.pid && child.exitCode === null && child.signalCode === null) {
      const exited = once(child, 'exit')
      child.kill()
      await exited
    }
    rmSync(profile,{recursive:true,force:true,maxRetries:3})
  }
}
async function measureFirefox(results, bench, input) {
  const stock = Boolean(process.env.FIREFOX_PATH)
  if (!stock) console.error('Using instrumented Playwright Firefox. Set FIREFOX_PATH to benchmark a stock browser.')
  const { result, userAgent } = await runFirefox(bench, input, stock ? 'direct' : 'playwright')
  const label = stock ? 'Firefox direct' : 'Playwright Firefox (instrumented)'
  results[label + ' ' + userAgent] = result
}
module.exports = {runFirefox, measureFirefox}
