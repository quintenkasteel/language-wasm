"""Build the same checked fixtures. Invoke from benchmark/compare."""
import json, os, shutil, subprocess, time
from pathlib import Path

out = Path('out')
out.mkdir(exist_ok=True)
os.environ['PATH'] = str(Path('node_modules/.bin').resolve()) + os.pathsep + os.environ['PATH']
emitter = os.environ.get('EMITTER','emitter')
commands = {
    'native': [emitter, 'native', 'out/native.wasm'],
    'release': [emitter, 'release', 'out/release.wasm'],
    'assembly': 'asc kernels.ts -O3 --runtime stub --initialMemory 32 --memoryBase 2097152 -o out/assembly.wasm'.split(),
    'assemblySIMD': 'asc kernels.ts -O3 --enable simd --runtime stub --initialMemory 32 --memoryBase 2097152 -o out/assemblySIMD.wasm'.split(),
    'rust': 'rustc --target wasm32-unknown-unknown -C opt-level=3 -C target-feature=+simd128 -C panic=abort -C strip=symbols --crate-type=cdylib kernels.rs -o out/rust.wasm'.split(),
    'moon': 'moon -C moon build --target wasm --release'.split(),
    'binaryen': 'wasm-opt -O3 --enable-simd --strip-debug out/native.wasm -o out/binaryen.wasm'.split()
}
samples = {name:[] for name in commands}
for _ in range(int(os.environ.get('BUILDS',3))):
    for name,cmd in commands.items():
        dest = out / (name+'.wasm')
        dest.unlink(missing_ok=True)
        if name == 'moon':
            subprocess.run(['moon','-C','moon','clean'],check=True)
        start = time.perf_counter()
        subprocess.run(cmd,check=True)
        samples[name].append(round(1000*(time.perf_counter()-start),3))
        if name == 'moon':
            shutil.copyfile('moon/_build/wasm/release/build/bench.wasm',dest)
        assert dest.stat().st_size
(out/'build.json').write_text(json.dumps(samples, indent=2)+'\n')
