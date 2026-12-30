# language-wasm

Build and edit WebAssembly modules in Haskell, validate them, and
emit either a binary or readable WAT. The library uses base, binary, bytestring,
containers, parsec, text and transformers. Assembly and validation run entirely in Haskell.

## Try it

Run `stack test`, then `stack run wasm-example`. The example prints WAT and
writes `add.wasm` in the current directory.

```haskell
{-# LANGUAGE OverloadedStrings #-}
import qualified Data.ByteString as B
import qualified Data.Text.IO as T
import Language.WebAssembly

main :: IO ()
main = do
  let expr = Add (Get32 (LocalIdx 0)) (Get32 (LocalIdx 1))
  m <- either (fail . show) pure (buildModule [] [exported "add" [I32,I32] expr])
  B.writeFile "add.wasm" (encode m)
  T.putStr (renderWat m)
```

```sh
node -e 'const bytes = require("fs").readFileSync("add.wasm"); console.log(new WebAssembly.Instance(new WebAssembly.Module(bytes)).exports.add(20, 22))'
```

Expected output is 42.

## Indexed Core 3.0 API

Use `Language.WebAssembly.Core.AST` for direct control of type groups, imports,
indices, initializers, instructions, elements, data, and custom sections.
`Core.fromAST` validates an editable tree. Only a checked `CoreModule` can
be serialized. For example, this function reads the size of the second
memory as an i64.

```haskell
{-# LANGUAGE OverloadedStrings #-}
import qualified Data.ByteString as B
import qualified Language.WebAssembly.Core as Core
import qualified Language.WebAssembly.Core.AST as W

main :: IO ()
main = do
  let ast = W.emptyModule
        { W.groups = [[W.Sub True [] (W.Function [] [W.I64])]]
        , W.memories = [W.Limits False 1 Nothing, W.Limits True 2 Nothing]
        , W.functions = [0]
        , W.bodies = [W.Body [] [W.Indexed W.MemorySize 1]]
        , W.exports = [("size", W.Functions, 0)]
        }
  checked <- either (fail . show) pure (Core.fromAST ast)
  B.writeFile "size.wasm" (Core.coreBytes checked)
```

- `Core.fromBinary` and `Core.fromWat` return checked modules.
  `Core.toAST` exposes the editable syntax and `Core.toWat` prints indexed WAT.
- `Sub` takes a final flag, supertype indices, and a shape. In `Ref` the
  Boolean means nullable. In `Limits` it selects 64-bit addressing. A
  `Body` stores runs of local declarations as (count, type) pairs.
- Function, memory, table, global and tag indices include imports in their
  respective spaces. Each recursive group binds its members simultaneously.
- The Core API handles recursive types, subtyping, GC, typed function
  references, tail calls, exceptions, multi-value control, multiple tables
  and memories, 64-bit addresses, bulk operations, SIMD and relaxed SIMD.

## Compiler and JavaScript integration

`Language.WebAssembly` provides a smaller convenience AST with signature
inference for the type section. `Build` offers typed integer expressions.
`Compiler` resolves symbolic names, attaches debug information and can
optimize before emission. Use the indexed Core API for constructs outside
this convenience layer.

Run `stack run canopy-example > canopy.wat` and `node canopy/run.mjs` to
exercise a closure with a captured integer, a recursive list, a tail call
and a host report. This demonstrates lowering directly from Haskell. The
Canopy source compiler is a separate project.

Generate an ABI using `JavaScript.coreManifest` for an indexed module or
`JavaScript.manifest` for a convenience module. Pass the parsed JSON to
`connect(bytes, abi, hosts)` in [bridge.mjs](js/bridge.mjs). The checked API
supports i32, i64 (BigInt), f32, f64, nullable externref, and multiple
results. Keep GC references and vectors internal. Use `readUtf8` and
`writeUtf8` for string slices in exported memory. Synchronous imports must
return their declared result immediately.

## Verification

Run `stack test` locally. Set `WASM_INTEGRATION=1` for Node and WABT,
and `WASM_BROWSERS=1` as well for Playwright Firefox and Chromium.
The [workflow](.github/workflows/test.yml) pins tool versions.

`bash scripts/conformance.sh` uses the pinned
[WebAssembly specification tests](https://github.com/WebAssembly/spec/tree/9d36019973201a19f9c9ebb0f10828b2fe2374aa/test/core).
The test tooling converts WAST scripts to module fixtures with wasm-tools.
Haskell must classify all 7,132 fixtures, including 2,476 valid binaries,
7 valid text inputs and 4,649 invalid inputs. Every accepted module must
round-trip through native binary and canonical WAT. The independent
validator checks both outputs. Wasmtime then runs the 258 original scripts
with all 2,229 executable modules replaced by Haskell-generated binaries.
No reference output substitutes for an unsupported module.

## Scope

The target is Core 3.0. Other profile selectors in the old IO API return
an error. Experimental proposals and the component model are outside this
target. The text reader supports the canonical indexed output and a subset
of hand-written WAT abbreviations. Most WAST fixtures arrive as binaries,
so the suite does not establish support for arbitrary WAT source or WAST
script parsing. Encoding normalizes LEBs, section layout and element
abbreviations, and moves custom sections to the end. Use the original
bytes when byte fidelity matters. Parsing uses resource limits including
100,000 vector entries, 1,024 binary control levels, 256 text nesting
levels and four million text characters. Validation cannot prevent runtime
traps or guarantee availability of proposals in a particular engine.

## Optimization

Both `optimize` and `compileOptimized` use `SpecializeGC`. The pass follows
known function references and immutable struct fields across small calls.
For example, the closure and recursive list in `canopy/Main.hs` reduce to
a wrapping addition of 12, a host report, and the return of that same value.
The unoptimized example is also emitted for differential testing.

The pass considers functions with i32 parameters and results that construct
a struct directly or through a constructor helper. It limits evaluation to 256 instruction visits
per candidate. It preserves void callbacks in order and abandons the
rewrite when it cannot account for an effect, trap or escaping reference.
Use `compileWith` or `optimizeWith` for explicit pass selection. The
indexed Core codec preserves the supplied program and does no optimization.

For repeated work, expose one loop over a buffer or a count. Keep the
checked bridge for calls from JavaScript. Functions taking zero to three i32 arguments and returning an i32 or
no result have specialized wrappers that check arity, arguments and
results without allocating an argument array on each invocation.

### Choosing a throughput-oriented build

`Compiler.compileFast` is an opt-in preset for SIMD-capable targets.
It specializes immutable GC values, simplifies integer arithmetic,
recognizes pure iterations and scans, lowers self tail calls and inlines
small helpers. Inlining and vector instructions can increase module size.
Choose the procedure by the output your application needs.

| Required result | Procedure | Behavior |
|---|---|---|
| Final state | `iterateI32` | `FastForward` can skip pure intermediate steps |
| Aggregate of updated states | `foldStepsI32` | No intermediate buffer, ordered reducer calls |
| Every updated state | `scanI32` | Checked output slice, eligible loops use SIMD |
| Fold of an existing packed array | `foldPackedSIMD` | Four i32 or two i64 values per vector plus a scalar tail |
| Immediate JS effect | An imported function | Preserves the callback at the point of use |

For custom passes, place `FastForward` after specialization and before
`TailLoops` or `InlineSmall`. It matches the exact `iterateI32` loop when
the step is a pure wrapping sequence of additions, subtractions and
multiplications by i32 constants. For an update of the form `a*x+b`, it
composes powers of the update in at most 31 iterations. Constant and
additive steps take constant time. Nonpositive counts preserve the seed.
Unknown calls, host effects, memory accesses and possible traps prevent
this shortcut.

`foldStepsI32 "summarize" "increment" "digest"` emits a function taking
state, signed count and initial accumulator. It calls `increment(state)`
and then `digest(accumulator, newState)` for each step, returning the last
accumulator. Include the two referenced procedures in the same program.
See [the example](optimizations/Main.hs) and [measurements](benchmark/README.md#throughput-preset).

### Batch generation

Use `Compiler.iterateI32 "batch" "step"` to generate a procedure taking
an initial state and signed count. It applies the i32-to-i32 step in
order, preserving effects and returning the last state. Non-positive
counts leave the state unchanged. `Compiler.scanI32 "scan" "step"` adds a
byte offset and writes each new state into memory 0. The whole output
range is checked before invoking the first step. A trap in the step may
leave a written prefix. See [the Canopy example](canopy/Main.hs).

For SIMD targets, insert `VectorizeScans` after `SpecializeGC` and
`FoldIntegers`, before `InlineSmall`. The pass recognizes the checked
`scanI32` loop when the step reduces to a pure wrapping sequence of
constant additions, subtractions and multiplications. It writes four successive states per store and runs the
original loop for up to three remaining states. Calls with side effects,
unknown steps and other loop shapes stay scalar. See the pass order in
[canopy/Main.hs](canopy/Main.hs) and [measurements](benchmark/README.md#buffered-updates).

For performance experiments, pass `TailLoops` and `InlineSmall` in that
order to `compileWith` after specialization. The first converts direct
self tail calls in procedures without extra locals to loop branches.
The second inlines small, straight-line i32 functions with a code growth
budget and reusable scratch locals. Neither changes function indices.
See [batch timings](benchmark/README.md#one-million-canopy-updates).

### Compiling collection operations

`Language.WebAssembly.Pipeline` specializes a single polymorphic stage list
at an `Int32` or `Int64` use site. The first numeric argument is a type
witness. The generated function takes the initial accumulator, signed
row count and unsigned byte offset at runtime.

```haskell
stages :: Num a => [Stage a]
stages = [MultiplyBy 3, AddBy 7, KeepAbove 0, MaskBy 65535, KeepBelow 50000]

small = foldPacked "small" (0 :: Int32) stages Sum
wide  = foldPacked "wide"  (0 :: Int64) stages Sum
field = foldField "field" (0 :: Int32) 2 1 stages Sum
```

Add the resulting procedures to a program with memory. The field example
returns a `Maybe Procedure` projecting the second value of each two-value
record. The loop checks the whole input, reads one field per row, uses
signed comparisons and selects the updated or previous accumulator.
All arithmetic wraps. Maps and predicates must be pure and total because
later operations may run even on discarded rows. The compiler backend
must supply these stages explicitly. This API covers integer pipelines
with sum, product or XOR reductions.

### Delivering effects in chunks

For state reports that can wait, pass a pure scan and a reserved,
four-byte-aligned memory slice to the JS bridge. This example reserves
16 KiB starting at byte offset zero. Avoid overlap with application data.

```js
import { batchI32 } from './js/bridge.mjs'
const { scan, memory } = instance.exports
const deliver = batchI32(scan, memory, 0, 4096)
const finalState = deliver(seed, count, (data, length) => {
  for (let i = 0; i < length; i++) report(data[i])
})
```

Only the first `length` entries are current. Copy before retaining them.
The adapter reuses its view until memory grows. Consume synchronously and
avoid growing memory while reading. An exception stops later chunks.
The current chunk has already been computed. Use the original synchronous
import if a callback must affect the very next step.

### Profile-guided inlining

Build a training module with `Language.WebAssembly.Profile.instrument`.
Exercise representative inputs and read the i64 globals named
`profile:<symbol>` as BigInt counts. Recompile the same program with
`compileHot passes threshold counts program`. The training counters stay
out of the release module. A hot function can be inlined at any of its
direct call sites, even a cold site. Eligible i32 bodies have at most 36
straight-line instructions and each caller gets a growth budget of 96.
Omit `InlineSmall` from the supplied passes for selective inlining.
Measure again on production workloads before enabling it by default.

See the [training and compilation example](optimizations/Main.hs) and
[comparisons](benchmark/README.md#combined-optimizations).

### Release output

`Compiler.compileRelease` starts with `compileFast`, removes unreachable
function definitions, remaps their indices and omits the binary debug
name section. It keeps imports, exported functions, start, table elements
and live function references. Use the resulting artifact's
`functionIndices` for lookups. Removed private symbols have no index.
Choose `compileFast` when you need debug names and stable function indices.

## Benchmarks

See the [cross-compiler results](benchmark/compare/README.md) and
[Canopy integration plan](benchmark/compare/PLAN.md) for a comparison
with JS, Rust, AssemblyScript, MoonBit and Binaryen.

Run `stack run canopy-example > canopy.wat`, `stack run wasm-benchmark`
and `node benchmark/run.cjs` with the Playwright browsers installed.
For Firefox timings set `FIREFOX_PATH` to a stock executable. The bundled
automation build can severely distort Wasm performance.
Set `NODE_ONLY=1` to use Node alone. The driver alternates execution order,
checks outputs, and reports samples in milliseconds. See
[benchmark results](benchmark/README.md) for the methodology and results.
