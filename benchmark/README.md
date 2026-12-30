# Native Wasm versus equivalent JavaScript

## Throughput preset

Run `stack run wasm-optimizations`, `node optimizations/check.mjs` and
`node benchmark/speed.mjs` from the repository root. Set
`WASM_BROWSERS=1` for the differential checks with Playwright installed.

The [run medians](speed.csv) are milliseconds on a shared Linux worker
using Node 24.24.0. Each variant gets 12 warmups and 30 timed samples
in rotating order. The table uses the median of five process medians.
Every timed result is checked. Startup and input preparation are excluded.

| Work per sample | JS | Wasm | Checked Wasm |
|---|---:|---:|---:|
| Map/filter/sum on one million i32 values | 1.807 | 0.243 SIMD, 1.465 scalar | — |
| Ordered hash of one million updates | 1.442 | — | 1.368 |
| 50,000 final-state queries | 5.078 | 3.505 | 3.622 |
| 100,000 short three-argument calls | 0.836 | 1.085 | 1.244 |

The JS fold uses a branchless mask over the same memory with a local
array argument. This is a faster JS baseline than the earlier combined
test. Compare columns within a row. The ordered hash runs entirely inside
each language and has no per-state observable callback. The small timing
difference for that row is inconclusive.

Both final-state implementations compose powers of a wrapping affine
update. Each query advances by 1,000,000 to 1,049,999 steps. The short
calls perform zero to seven steps. JS still wins these frequent tiny calls.
For the previous checked wrapper, the same final-state and short-call
tests took 7.217 and 7.751 ms respectively. The old and new processes
alternated which ran first. To reproduce the old timings, run this
benchmark with only the bridge import pointed at `js/bridge.mjs` from
commit `4e7d6a9`. The Wasm module stays identical.

## Combined optimizations

Run from the checkout with Node 24 and Stack.

```sh
stack run canopy-example > canopy.wat
stack run wasm-optimizations
node optimizations/check.mjs
node benchmark/combined.mjs
```

[Per-process medians](combined.csv) come from five Node 24.24 processes
on a shared Linux worker. Each runs nine warmups and 21 timed samples
per variant, rotating order within each workload. The table shows the
median of the process medians in milliseconds per million iterations.
Startup, training and allocation of input buffers are excluded.

| Workload | Best JS | Baseline Wasm | Optimized Wasm |
|---|---:|---:|---:|
| State reporting | 10.201 | 22.660 | 14.497 |
| Affine scan | 2.244 | 2.406 | 0.779 |
| Fused map/filter/fold | 7.778 | — | 1.518 |
| Integer mix | 8.955 | 8.551 | 8.769 |

No unfused Wasm collection baseline was measured. Profile-guided
inlining gave no consistent speedup across the five processes.

* The FFI benchmark hashes every state in JS in the same order. The
  synchronous version makes one import call per state. The chunked
  version uses a SIMD scan, a reusable 16 KiB slice and 245 calls to
  the JS consumer. This measures the combined change to computation
  and delivery. A consumer that must intervene between steps still
  needs synchronous calls.
* The affine scan writes each successive value of a wrapping multiply
  and add. The baseline uses the original scalar step call. Outputs
  are checked outside the timer.
* The fold maps, filters twice and sums over packed i32 values. JS
  variants use a branch, a conditional, a mask or arithmetic shifts.
  The shift version reads a separate JS-owned copy of the input.
  The other variants share the Wasm input. The table uses the lowest
  JS median for this workload.
* The mix workload repeats four multiply/XOR pairs per step. Both Wasm
  variants lower tail recursion to a loop. The profile build also
  inlines the hot helper. Keep profile feedback optional and check
  the target runtime before shipping it.

The measurements cover isolated kernels. Full Canopy applications can differ.

## Firefox diagnosis

The older Firefox numbers below came from the Firefox build bundled
with Playwright. They should not be used to predict stock browser
performance. Use `FIREFOX_PATH` to run a stock executable with a fresh
temporary profile. Only use the Playwright build to check functionality
or reproduce the instrumented measurements. No settings in an existing
profile are changed.

### Separating the build from the driver

The same page ran on the same host with the same Haskell-generated
modules. These are medians in milliseconds per million state updates
and per dot product of approximately 524,288 pairs. Lower is faster.

| Firefox configuration | Scalar scan | SIMD scan | SIMD dot product |
|---|---:|---:|---:|
| Debian Firefox 153.5.1 ESR, defaults | 0.94 | 0.50 | 0.13 |
| ESR, optimizing compiler disabled | 2.31 | 1.13 | 0.50 |
| ESR, baseline compiler disabled | 0.94 | 0.38 | 0.13 |
| Playwright Firefox 153.0, launched directly | 7.56 | 3.25 | 2.66 |
| Same build, driven by Playwright | 7.00 | 2.88 | 2.78 |

Disabling the baseline compiler in the bundled build failed with
`no WebAssembly compiler available`. The same test succeeded on ESR.
Launching the bundled binary directly retained the slowdown. The
instrumented build was even slower than baseline-only ESR, so losing
the optimizing compiler explains only part of the difference.

The bundled Firefox 153.0 archive registers a Juggler frame actor
before processing the automation flag. Its frame runtime constructs a
Debugger and adds the page global as a debuggee. See
`chrome/juggler/content/components/Juggler.js` and
`chrome/juggler/content/content/Runtime.js` inside the build's
`omni.ja`. Mozilla's [compiler selection code](https://github.com/mozilla-firefox/firefox/blob/main/js/src/wasm/WasmCompile.cpp)
explains why debug instrumentation keeps Wasm in baseline code.
This fits the observations. These builds also differ in patch level
and build configuration. The experiment does not isolate a single
patch or directly trace the tier of every call.

### Reproduction

Build both examples as described below. Set the path to the executable
itself and use an ordinary, unmodified Firefox installation. The direct
runner serves exactly one generated page on a random loopback port and
deletes its temporary profile on exit.

```sh
export FIREFOX_PATH=/usr/lib/firefox-esr/firefox-esr
node benchmark/tiers.cjs stock packaged playwright baseline optimized packaged-optimized node chromium
node benchmark/updates.cjs --buffer
```

The two preference controls and packaged-optimized probe are diagnostic
only. They disable one Wasm compiler in a disposable profile. Neither is
a deployment recommendation. Use default settings for application timings.

[Run medians](tiers.csv) cover three fresh launches per configuration.
The failed packaged-optimized probe ran once and has no timing. The
tier diagnostic warms the functions, rotates seven tasks through seven
warmup and fourteen timed rounds, and checks outputs. It averages eight
scans or sixteen dot products per sample. Use the separate buffer driver
for JS comparisons because the mixed diagnostic has different call sites
and JS tiering behavior. All timings were collected headless on a shared
Linux worker. Timer precision, background activity and compiler tiering
make small differences unreliable.

### Buffered updates

The new SIMD pass emits four consecutive states per store when the
specialized step adds a constant. Each cell gives milliseconds per
million states, using the median of three run medians with eight warmups
and twenty measured samples per run. Each sample averages eight scans.
The driver rotates the order, checks return values and verifies the
entire final output buffer outside the timer. No callback runs per state.

| Runtime | JS on Wasm memory | JS on own array | Scalar Wasm | SIMD Wasm |
|---|---:|---:|---:|---:|
| Node 24 | 1.172 | 1.156 | 0.458 | 0.161 |
| Chromium 158 | 0.812 | 0.894 | 0.581 | 0.137 |
| Firefox ESR 153 | 1.812 | 1.688 | 0.750 | 0.250 |

### Synchronous callbacks on stock Firefox

Run `node benchmark/updates.cjs` with the same environment. With one
synchronous JS report per update, the fastest Wasm variant (tail calls)
took 17 ms per million updates on ESR, compared with 37 ms for JS using
the original closures and list and 5 ms for JS simplified to the same
addition. These are medians of three run medians with six warmups and
18 timed rounds. All variants check the callback count, order-sensitive
hash and final state. The buffer test above omits the callback and its
hashing work. It is suitable when the consumer can wait for the batch.
Keep the synchronous API when intermediate effects are observable.

## One million Canopy updates

Historical results from f9eaf00 follow. Firefox here and in the remaining
tables refers to the Playwright build. The original buffered test had
three implementations and no vectorized scan.

Run `stack run canopy-example > canopy.wat` first. The two commands
below measure different delivery contracts. Times in [updates.csv](updates.csv)
are milliseconds per million updates, reported as the median of five
run medians on a shared Linux worker. Each run rotates the execution
order with six warmups and 18 measured samples. Small differences may
be noise. The benchmark prints its sample arrays as JSON.

### Synchronous reports

`node benchmark/updates.cjs` checks the final state, report count and
order-sensitive checksum. Every update invokes the same JS callback.
The extra hashing and larger batch size change this workload relative
to the earlier measurements below.

| Implementation | Node 24 | Chromium 158 | Firefox 153 |
|---|---:|---:|---:|
| JS closure and list | 8.53 | 30.95 | 22.50 |
| JS simplified arithmetic | 6.27 | 21.35 | 3.00 |
| Wasm, one call per update | 14.17 | 37.00 | 20.00 |
| Wasm, one batch with tail calls | 13.80 | 31.35 | 23.00 |
| Wasm, batch with loop | 14.62 | 32.75 | 19.00 |
| Wasm, batch with loop and inlining | 14.13 | 34.80 | 17.00 |

The fastest Wasm variant differed by engine. Simplified JS was fastest
on each engine. Both compiler passes are opt-in.

### Buffered states

`node benchmark/updates.cjs --buffer` writes every intermediate result
into a preallocated Int32Array. No per-step callback or hash is required.
Each sample times eight batches of one million updates and divides by
eight. The driver checks the final state and every element of the last
batch outside the timer. Memory allocation, copying and downstream
processing are excluded.

| Implementation | Node 24 | Chromium 158 | Firefox 153 |
|---|---:|---:|---:|
| JS writing Wasm memory | 1.16 | 0.78 | 1.25 |
| JS writing its own array | 1.12 | 0.78 | 1.25 |
| Wasm scan | 0.50 | 0.52 | 6.06 |

Use this path when consumers can read the entire slice after the batch.
It changes when consumers can observe results. It cannot replace a
callback that can cancel an update, throw or affect the next state.

## Specialization, batching and SIMD

Five fresh runs per engine on a shared Linux worker. Values are median
times in **milliseconds** across five per-run medians. Lower is faster.
Version numbers and all individual medians are in [optimized.csv](optimized.csv).
Each comparison checks equivalent outputs. The pre-specialization Canopy
module and the previous checked bridge were measured during the same
runs. Workloads run in a fixed sequence and JS/Wasm ordering alternates
within each workload. These are microbenchmarks, with coarse timer resolution
in Firefox and some background load. Small differences are inconclusive.

| Workload | Node 24 | Chromium 158 | Firefox 153 |
|---|---:|---:|---:|
| 250k updates, JS | 2.49 | 4.60 | 6.00 |
| 250k updates, previous Wasm | 4.69 | 7.00 | 18.00 |
| 250k updates, specialized Wasm | 3.56 | 6.20 | 5.00 |
| 2M steps, direct JS | 2.56 | 2.60 | 4.00 |
| 2M calls, previous checked Wasm | 76.68 | 77.70 | 166.00 |
| 2M calls, specialized checked Wasm | 17.22 | 22.40 | 20.00 |
| 2M steps in one checked Wasm call | 2.52 | 2.50 | 8.00 |
| Dot product, JS | 8.91 | 10.30 | 26.00 |
| Dot product, scalar Wasm | 11.74 | 12.70 | 105.00 |
| Dot product, SIMD Wasm | 1.82 | 2.00 | 61.00 |

## What changed

The Haskell pass tracks immutable local allocations and known call targets.
It interprets only a bounded set of operations, then emits a smaller
native AST. The callback-heavy example still makes 250,000 host calls.
The checked bridge selects a direct unary i32 wrapper once during linking.
The batched recurrence crosses the bridge once and performs the same
two million steps inside Wasm. That batching is appropriate only when
the intermediate values do not need to be observed by JS.

The dot product reads two adjacent Int32Arrays directly from Wasm memory.
It sums products modulo 2^32, so reassociation is exact. Each timed sample
runs 32 dot products of slightly varying lengths, about 16.8 million
pairs overall. The vector version uses i32x4.mul and i32x4.add, reduces
four lanes, and handles the final zero to three elements with scalar
instructions. Both Wasm implementations are hand-built with AST constructors.
The optimizer does not automatically vectorize arbitrary loops. Input
preparation is outside the measurement. Data copying could change the
result for applications that do not already use shared views.

### Research behind the choices

- [V8 on compiling garbage-collected languages](https://v8.dev/blog/wasm-gc-porting)
  describes escape analysis and resolving indirect calls. These guided
  the bounded specialization pass. No external optimizer is invoked.
- [V8 on speculative inlining](https://v8.dev/blog/wasm-speculative-optimizations)
  explains why engines can improve indirect calls after observing their
  targets. The benchmark warms both implementations and keeps separate
  creation measurements.
- [V8 on SIMD](https://v8.dev/features/simd) describes applying one operation
  to multiple independent values. The sequential recurrence has a dependency
  between iterations, so the vector experiment uses the independent products
  of two arrays instead.
- [MDN on JS builtins and glue overhead](https://developer.mozilla.org/en-US/docs/WebAssembly/Guides/JavaScript_builtins)
  motivates measuring repeated transitions separately from bulk computation.

### Reproduce the comparison

Use the commands below from the repository root with Stack, Node and
Playwright installed. The old bridge is optional. Its benchmark is omitted
when BASELINE_BRIDGE is unset. The example builds both compiler variants.

```sh
stack run canopy-example > canopy.wat
stack run wasm-benchmark
git show 354e0a5dd2bf0836c0435c3a6895be0b4d33a7c2:js/bridge.mjs > /tmp/language-wasm-before.mjs
BASELINE_BRIDGE=/tmp/language-wasm-before.mjs node benchmark/run.cjs
```

## Earlier measurements before specialization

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

### Original setup

For the original harness use commit `354e0a5` and run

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
