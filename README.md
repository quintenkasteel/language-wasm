# language-wasm

Build small WebAssembly modules in Haskell, check their operand stacks, and
emit either a binary or readable WAT. The library uses only base, bytestring,
text and containers. No external assembler is needed to emit a module.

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

## API and scope

- `Language.WebAssembly` re-exports the public API.
- `Build` provides typed integer expressions and automatically exports named
  definitions after imports. An expression mixing `Const32` and `Const64` in
  a single addition fails to type-check. Local indices and their types still
  need validation against the enclosing function.
- `AST` gives direct control over imports, functions, locals, calls and exports.
  Function indices start with imports. Local indices start with parameters.
- `validate` checks the module and returns the first structured error.
  Positions are zero-based. `Mismatch expected actual` refers to the current
  stack operand. Only a validated module can be passed to `encode` or `renderWat`.
- Supported instructions are i32 and i64 constants, addition, subtraction,
  multiplication, local.get/set/tee, direct call and drop. Functions have
  zero or one result. Binary signatures are shared in first-use order.

This is an experimental compiler backend for small, trusted, in-memory
modules. It assumes section sizes and vector lengths fit in a Wasm u32.
Validation does not enforce engine-specific resource limits or prevent
runtime traps. There is no binary decoder, text parser, branching, memory,
floating point or WasmGC support yet.

## Tests

`stack test` runs Hspec, two 1,000-case QuickCheck properties and golden checks.
With Node.js and WABT (wat2wasm and wasm-validate) on PATH, run the full suite.

```sh
WASM_INTEGRATION=1 stack test --rerun-tests --ghc-options=-Werror
```

The integration test reassembles emitted WAT, compares the complete binary,
and executes both outputs in Node. It exercises host calls, forward references,
multi-byte indices and lengths, escaped UTF-8 names, signed integer boundaries
and overflow. The next increment should cover structured control flow and
branch validation before adding a decoder or expanding the type system.
