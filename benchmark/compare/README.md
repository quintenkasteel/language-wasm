# Cross-compiler Wasm comparison

[Implementation plan and architecture review](PLAN.md) · [Runtime samples](samples.csv) · [Build times](builds.json)

## Results

Node 24.24.0 on a shared Linux x86-64 worker reporting AMD EPYC 9V74.
Times are milliseconds for 262,144 operations. Lower is faster. Each
column is a separate workload. The second table includes startup and size.

| Variant | Loop | Fold | Callbacks | Single calls |
|---|---:|---:|---:|---:|
| js | 0.3859 | 0.3782 | 1.7673 | 0.3684 |
| native | 0.3946 | 0.0705 | 4.8754 | 1.4208 |
| release | 0.3216 | 0.0692 | 4.5156 | 1.3607 |
| binaryen | 0.3149 | 0.1278 | 4.0104 | 1.1796 |
| rust | 0.3246 | 0.1453 | 4.6288 | 1.2693 |
| assembly | 0.3692 | 0.3762 | 4.4905 | 1.2411 |
| assemblySIMD | 0.3296 | 0.1298 | 4.8874 | 1.4544 |
| moon | 0.3221 | 0.3573 | 4.9631 | 1.3913 |

| Variant | Bytes | Gzip | Buffer KiB | Peak RSS KiB | Build ms | Compile ms | Instantiate ms | First result ms |
|---|---:|---:|---:|---:|---:|---:|---:|---:|
| js | 689 | 368 | 1024 | 44424 | — | 0.1580 | 0.0579 | 0.2450 |
| native | 507 | 375 | 2048 | 46536 | 16.93 | 1.4688 | 0.1732 | 1.6982 |
| release | 456 | 343 | 2048 | 46540 | 14.59 | 1.1234 | 0.1507 | 1.4023 |
| binaryen | 492 | 336 | 2048 | 46406 | 937.22 | 0.9590 | 0.1626 | 1.6101 |
| rust | 994 | 642 | 2112 | 46472 | 176.60 | 0.9142 | 0.1488 | 1.2081 |
| assembly | 272 | 214 | 2048 | 45892 | 2481.46 | 0.9760 | 0.1490 | 1.2362 |
| assemblySIMD | 465 | 313 | 2048 | 46346 | 2264.08 | 0.5041 | 0.1160 | 0.8754 |
| moon | 488 | 374 | 2112 | 46022 | 292.71 | 1.4014 | 0.1843 | 1.7796 |

The native release build had the lowest median fold time, about 5.5 times
faster than this JS fold and 1.9 times faster than the explicit AssemblyScript
SIMD fixture. The two Haskell presets were very close. Binaryen reduced
the native module's compressed size but increased the fold time. Several
scalar loop times are close enough that their ordering is inconclusive.
JS led both the callback and single-call workloads. The smallest artifact
was scalar AssemblyScript. Small timings on a shared worker are noisy.

### What the rows mean

- **js** runs the source in `kernels.js.txt` as a function body in V8.
  The size is unminified source. The fold uses a branchless integer mask.
- **native** runs the output of the Haskell `compileFast` preset with
  `foldPackedSIMD`. **release** uses `compileRelease`, which also drops
  dead definitions and omits the function name section. In this example
  the two builds have the same live functions. The 51-byte saving is
  debug information. Unit tests separately exercise removal and remapping.
- **binaryen** postprocesses the native file with Binaryen 134 at
  `-O3 --enable-simd --strip-debug`. It is independent of the Haskell
  compilation pipeline.
- **rust** uses rustc 1.101.0, opt-level 3, no standard library and
  simd128 enabled. The installed disassembler showed vector instructions.
- **assembly** and **assemblySIMD** use AssemblyScript 0.28.21 with the
  stub runtime at O3. The second build explicitly processes four lanes.
- **moon** uses MoonBit's linear-memory Wasm release target. Its input
  access is a single inline Wasm load. Arithmetic and loops are MoonBit.

### Workloads and checks

The loop applies a wrapping multiply by 31 and XOR with 19. The fold
maps each signed i32 to three times its value plus seven with wraparound,
keeps positives, takes the low 16 bits, keeps values below 50,000 and
sums modulo 2^32. The callback loop reports each new state to JS, which
counts and hashes the values. The single-call test instead calls the
one-step function from JS for every iteration. V8 may inline the JS case.
The ABI uses raw exports, excluding the optional checked bridge.

Preflight checks compare against a scalar reference, including negative
counts, short tails, signed extremes and exact callback sequences. The
timed runs check every result and the callback count and order-sensitive
hash outside the timer. The caller supplies only valid input ranges.
These fixtures differ in bounds checks, layout and runtime conventions.
They are test code for trusted inputs.

Each target runs in eight fresh Node processes, rotating process order.
Each worker rotates workload order, warms up for 24 rounds and records
24 more. The table shows medians of the eight worker medians. Short-input
tests run in separate processes because they changed JS optimization
behavior in a pilot. Timed runs characterize full-size inputs only.

### Interpreting build, memory and startup

Build time covers three external command invocations per target, with
preinstalled dependencies. For Haskell this is running a **precompiled
emitter** from an in-memory program, excluding GHC and Stack. Binaryen
time covers only the additional optimizer command. MoonBit is cleaned
before each build, with its core already bundled. Rust and AssemblyScript
compile source. These costs answer different questions and should not
be used to rank compiler implementation speed.

Compile measures V8 module creation or JS function construction after
reading bytes. Instantiate measures instance creation or JS factory
execution. First result spans both and a single call, excluding Node
launch and file I/O. Lazy compilation can move work between phases.
The table reports separate medians, so columns need not sum. Buffer size
is the full Wasm linear memory or the JS typed array. All use 1 MiB of
input data. Peak RSS includes V8, the harness and runtime allocations
through the timed workloads. It is not a measurement of live application
heap. Gzip uses Node's default compression. These kernels exclude
application loading, DOM updates and sustained GC pressure.

## Reproduce

Install Stack with the repository resolver, Node 24, Python 3, Rust
with `wasm32-unknown-unknown`, and the MoonBit CLI with its Wasm core
bundled. This run used GHC 9.6.6 with -O1, moon 0.1.20261218 (6ec65ea)
and moonc v1.0.0-rc3+59b6157b9. The CLI and core archive SHA-256 values
were `578dae6dfa7abb5d2a3e7c5072457daeacfeb0ae025623a987a576d43cc10e74`
and `29b5deb23d0deee17dfac59f71a68e74df41d5c6fc3a94a8029a50404c88c5e8`.
Package versions for the JS-based compilers are locked in this folder.

From the repository root run

```sh
stack build language-wasm:exe:wasm-compare
export EMITTER="$(stack path --local-install-root)/bin/wasm-compare"
cd benchmark/compare
npm ci --ignore-scripts
python3 build.py
node suite.mjs
python3 report.py out
```

The build script cleans only the MoonBit fixture's build cache and
replaces outputs under the ignored `out/` directory. Run
`python3 report.py` to recompute the published tables without any
compiler or Node installation. CI exercises JS and both native presets
with one worker per variant. Full cross-toolchain runs are manual.
