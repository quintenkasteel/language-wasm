import assert from 'node:assert/strict'
import { readFileSync } from 'node:fs'
import { exercise } from './cases.mjs'

const variants = ['plain','fast','hot','speed']
for (const name of variants) {
  await exercise(assert, name, readFileSync('opt-'+name+'.wasm'))
}

if (process.env.WASM_BROWSERS === '1') {
  const { chromium, firefox } = await import('playwright')
  for (const engine of [chromium,firefox]) {
    const browser = await engine.launch({headless:true})
    try {
      const page = await browser.newPage()
      const files = new Map([
        ['/', ['text/html','<!doctype html>']],
        ['/cases.mjs',['text/javascript',readFileSync('optimizations/cases.mjs')]],
        ['/js/bridge.mjs',['text/javascript',readFileSync('js/bridge.mjs')]],
        ...variants.map(name=>['/'+name,['application/wasm',readFileSync('opt-'+name+'.wasm')]])
      ])
      await page.route('**/*',route=>{
        const url = new URL(route.request().url())
        const file = files.get(url.pathname)
        if (url.origin !== 'https://canopy.test' || !file) return route.abort()
        return route.fulfill({ contentType:file[0], body:file[1] })
      })
      await page.goto('https://canopy.test/')
      await page.evaluate(async names=>{
        const { exercise } = await import('/cases.mjs')
        const check = {
          equal(a,b) { if (!Object.is(a,b)) throw Error('Mismatch '+a+' vs '+b) },
          throws(fn,expected) {
            try { fn() } catch (e) {
              if (expected instanceof RegExp ? expected.test(e.message) : e instanceof expected) return
              throw e
            }
            throw Error('Missing exception')
          }
        }
        for (const name of names) {
          await exercise(check,name,await (await fetch('/'+name)).arrayBuffer())
        }
      },variants)
      console.log(engine.name(),browser.version(),'all optimization variants passed')
    } finally { await browser.close() }
  }
}
