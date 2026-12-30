# Native Wasm versus equivalent JavaScript

Five fresh runs on a shared Linux worker, using Node 24.24.0, headless
Chromium 158.0.8127.0 and headless Firefox 153.0. Each cell gives
**JavaScript / Wasm** in milliseconds, lower is faster. Values are the
median of the five per-run medians. Short timings, especially Firefox
with its coarse timer, are approximate. Small differences can be noise.

| Work per sample | Node | Chromium | Firefox |
|---|---:|---:|---:|
| 250k Canopy example updates | 2.66 / 5.46 | 4.6 / 7.1 | 5 / 18 |
| 4M integer iterations | 5.26 / 5.00 | 5.4 / 5.5 | 7 / 17 |
| ~8M float64 squares and additions | 8.55 / 8.25 | 9.2 / 9.0 | 13 / 92 |
| 2M small calls | 2.67 / 7.62 | 2.6 / 8.7 | 4 / 15 |
| 2M calls through a checked Wasm wrapper vs direct JS | 2.76 / 80.32 | 2.5 / 77.7 | 4 / 168 |
| 50 creations and first calls | 14.21 / 15.13 | 4.5 / 8.5 | 6 / 12 |

For the Canopy workload the JS driver calls a function 250,000 times.
Each call creates a closure capturing 10, builds a two-element list,
folds the list, reports the result to a JS callback and returns it. The
Wasm side uses [the compiler example](../canopy/Main.hs) with WasmGC,
typed references and tail calls. The equivalent JS function uses a
closure, linked objects and an iterative fold. Both sides check report
counts and checksums. This measures a callback-heavy program and includes
crossing the JS boundary in both directions. It is not a measurement of
compiling Canopy source or a complete browser application.

The numeric loops keep work within one engine and use wrapping i32
arithmetic or the same Float64Array. For small calls, JS can inline its
own function. The checked row also includes argument and return checks
only on the Wasm side. The creation test uses unique export names,
a 4 MiB memory or typed array, and one call. It compares new Function
with WebAssembly.Module and Instance in memory, excluding network,
Haskell build time, bridge setup and fixture generation.

## Reproduce

From the repository root with Stack, Node and Playwright installed, run

```sh
stack run canopy-example > canopy.wat
stack run wasm-benchmark
node benchmark/run.cjs
```

[Main.hs](Main.hs) builds the workloads and all startup variants via
the Haskell AST. [run.cjs](run.cjs) alternates order and rejects unequal
results. It prints raw sample arrays and the JS time divided by the Wasm
time. Each run takes five warmups and 15 measured samples per workload,
except creation which uses two warmups and 11 samples. See the
[per-run medians](medians.csv). Timing is informational. CI checks
correctness without a speed threshold.

For Canopy, keep hot loops and state transitions together and batch
host requests. A call to a checked wrapper for every small arithmetic
operation costs much more than the arithmetic in these measurements.
