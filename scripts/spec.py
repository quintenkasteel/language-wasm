"""Generate module-level validation cases from an unpacked wg-3.0 test/core directory."""
from pathlib import Path
import json
import subprocess
import sys

sources = sorted(Path(sys.argv[1]).rglob("*.wast"))
assert len(sources) == 258, f"Expected 258 Core 3.0 scripts, got {len(sources)}"
for i, source in enumerate(sources):
    folder = Path(sys.argv[2]) / f"{i}-{source.stem}"
    folder.mkdir(parents=True, exist_ok=True)
    subprocess.run(["wasm-tools", "json-from-wast", source, "--wasm-dir", folder,
                    "-o", folder / "spec.json"], check=True)
    for cmd in json.loads((folder / "spec.json").read_text())["commands"]:
        if "filename" not in cmd:
            continue
        good = cmd["type"] in ("module", "module_definition", "assert_unlinkable", "assert_uninstantiable")
        print("valid" if good else "invalid", cmd["module_type"], folder / cmd["filename"])
