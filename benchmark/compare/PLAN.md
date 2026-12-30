# Canopy Wasm backend and optimizer plan

## Scope and evidence

The [reproducible comparison](README.md) runs equivalent integer kernels through
JavaScript, two native Haskell presets, Binaryen applied to the native output,
Rust, two AssemblyScript configurations and MoonBit. It measures delivered
bytes, compilation, instantiation, first result, memory, throughput and both
directions of the JS boundary. The release preset and its reachability tests
live in this package. The Canopy compiler front end is a separate project.
The steps below distinguish the remaining compiler integration from the
package work already exercised.

## Architectural findings

### MoonBit

[MoonBit's FFI documentation](https://docs.moonbitlang.com/en/stable/language/ffi.html)
describes the differences between its linear-memory and WasmGC backends.
Its WasmGC representation uses managed structures and arrays. Callback
interoperability can ask the host to bind an environment to a function.
The comparison uses MoonBit's linear-memory backend, a reserved slice and
one Wasm load intrinsic. The numbers say nothing about its GC backend.

For Canopy, keep one typed intermediate representation through specialization.
Choose a physical layout per target. Represent homogeneous numeric buffers
as contiguous elements. Use GC references for escaping immutable nodes,
recursive lists and captured environments. Flatten nonescaping values only
when every use is understood. Generate a direct call at known arity, and
allocate an environment only when a closure escapes or is partially applied.
Cache exported callback identities per instance with explicit release for
listeners. Test equality, removal, nested reentry and collection after disposal.

### Elm-to-C fork

The [Elm fork's architecture notes](https://github.com/brian-carroll/elm-compiler#architecture-challenges)
describe C generation, Emscripten, a JS runtime, heap roots for initialized
top-level values, constructor helpers and arity-specific application.
Two issues matter for a direct Wasm backend. Lost type annotations made it
hard to distinguish integral floats in incoming messages and to select
layouts for tuple, cons and union projections.

Carry the resolved type, constructor tag, field identity, representation
and origin span through lowering. Generate message decoders from that
schema. Test 1.0, negative zero, numbers outside i32 and millisecond
timestamps. Match the JS backend's observable numeric semantics. Use i32
only where proved safe or explicitly wrapping. Do not silently truncate
time values. Emit an immutable copy on record updates when aliases survive.
Compile union cases to checked tag dispatch with typed projections.
Keep browser APIs in one JS adapter. Initialize module values in dependency
order, once per instance, before accepting events.

### Binaryen audit

Compared against [the optimizer overview](https://github.com/WebAssembly/binaryen#binaryen-optimizer)
and the installed Binaryen 134 pass list. These are coverage comparisons,
not claims of identical algorithms. The external tool is a benchmark dependency
only. The library produces its own validated binary.

| Area | Native coverage | Next implementation and safety gate |
|---|---|---|
| Global dead code | Release build keeps imports, exported functions, start, table entries and reachable calls/references. It renumbers functions and removes unused definitions. | Extend to indexed Core only after enumerating every section that carries an index, including custom relocation metadata. Verify remapped exports, indirect calls and recursive types. |
| Local dead code and constants | Unreachable suffix removal, integer folding, local fusion | Add identity simplifications that preserve evaluation. Test division traps, nested branches and effectful discarded values. |
| Escape analysis and GC | Bounded evaluation of locally constructed immutable fields and known closures | Track aliases and use sites across control-flow joins. Bail out on unknown calls, mutations or observable identity. Test shared tails and escaping fields. |
| Local common expressions | Limited reuse through specialization | Start with total scalar expressions and versioned locals in a single block. Forget entries on writes. Never reuse mutable reads across imports. Measure extra locals and bytes. |
| Global value numbering | No general pass | Build a typed control-flow graph, dominator tree and merge values. Require domination and equal effect versions. Differential-test diamonds and loops before enabling rewrites. |
| Loop invariants | Specialized affine iteration and SIMD rewrites | Hoist only total pure expressions independent of loop-carried values. Exercise zero-trip loops, early exits and traps. |
| Inlining and specialization | Bounded straight-line calls, optional profile counts, GC specialization | Collect call-site counts and compare saved calls against code growth. Keep cold code small. Never assume profile observations prove a type. |
| Function deduplication | No general merge | Start with identical private bodies that are never exported, stored, referenced or table-visible. Preserve distinct observable function identities. |
| Size | Release strips debug names and compacts reachable functions | Compare raw and compressed size separately. Evaluate local coalescing and segment packing on real programs. Preserve write order, overlap and initialization traps. |

## Ordered implementation backlog

1. **Typed adapter in Canopy.** Capture the same typed program used by its
   JS backend. Add a target flag and lower literals, lexical bindings,
   direct applications, conditionals and tail calls to `Compiler.Program`.
   Return a located diagnostic on unsupported expressions. Run each source
   fixture through both backends and compare values, traps and effect traces.
   Gate on no silent JS fallback and exact parity for the supported subset.
2. **Data and functions.** Add a layout table keyed by canonical type and
   type arguments. Lower recursive groups, tuples, records, updates, union
   constructors, pattern matching, captured closures, currying and mutual
   recursion. Compare with the JS backend on nested cases, shared values,
   partial applications and a million tail iterations. Exercise unknown
   calls in both positive and negative optimization tests.
3. **Runtime and FFI.** Generate one ABI manifest for imports, exports and
   message payloads. Validate UTF-8 ranges, external handles and async
   completion tokens. Keep UI updates in order. Batch only deferred effects.
   Gate on a counter, a form with validation, a delayed request, a
   subscription teardown and a keyed list with focus preservation.
4. **Automatic collection lowering.** Recognize typed map/filter/fold
   chains with proven purity and the exact wrapping semantics of the
   packed pipeline. Select scalar, SIMD or ordinary list lowering.
   Include conversion costs. Compare empty, short, unaligned, overflowing,
   aliased and multi-million-element inputs. Retain the scalar path if
   target features or semantic proofs are missing.
5. **Optimization experiments.** Implement the audit rows one pass at a
   time. Validate before and after each pass. Compare the original,
   native release, individual pass and Binaryen outputs on identical
   fixtures. Save the smallest failing program, pass order and random seed.
   Require exact values, effect order and trap timing before accepting
   speed or size gains.
6. **Application benchmarks.** Build a typed JSON decoder, persistent
   dictionary updates, list transforms, a record-heavy reducer and a
   browser task list. Include GC, allocation, UTF-8 conversion and DOM
   work where applicable. Compare stock Firefox, Chromium and WebKit
   on x86-64 and ARM64. Record tool versions, distributions, cold and
   warm startup, transfer size, live heap and peak RSS. Keep automated
   browser builds for correctness. Publish medians and ranges with raw
   samples and investigate reversals across runtimes.
7. **Release decision.** Keep a portable preset and make SIMD feature
   requirements explicit. Enable a pass by default only after parity,
   measured repeatability on the intended workloads and review of
   regressions in startup, compressed size and memory. Keep the existing
   JavaScript target available during rollout. Record target, pass list
   and dependency versions with each artifact so a regression can be
   reproduced and the individual pass disabled.

## What this comparison cannot settle

The case study covers one small shared ABI. Most input storage is
preallocated, there is no renderer, and peak RSS includes the Node process.
It cannot predict browser interaction latency, sustained GC pressure,
whole-application bundle size or a universal ranking of languages. The
next useful decision depends on the typed Canopy adapter and source fixtures.
