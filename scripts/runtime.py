"""Re-run the reference scripts, swapping executable modules for rebuilt bytes.

No assertion or action is edited. Module identities are taken from the WAST
manifest. Offsets are measured in the original text to preserve comments,
strings, malformed test data and nested quoting.
"""
from pathlib import Path
import json
import re
import subprocess
import sys

TOKEN = re.compile(r';;[^\n]*|\(;|[()]|"(?:\\.|[^"\\])*"', re.S)


def ranges(text):
    pos = depth = comment = line = 0
    start = first = 0
    while pos < len(text):
        if comment:
            left = text.find("(;", pos)
            right = text.find(";)", pos)
            assert right >= 0
            nested = 0 <= left < right
            end = (left if nested else right) + 2
            line += text.count("\n", pos, end)
            pos = end
            comment += 1 if nested else -1
            continue
        token = TOKEN.search(text, pos)
        if not token:
            break
        line += text.count("\n", pos, token.start())
        pos = token.end()
        if token[0] == "(;":
            comment = 1
        elif token[0] == "(":
            if depth == 0:
                start, first = token.start(), line + 1
            depth += 1
        elif token[0] == ")":
            depth -= 1
            if depth == 0:
                yield first, line + 1, start, pos
        line += token[0].count("\n")
    assert not depth and not comment


def rebuild(folder, output):
    spec = json.loads((folder / "spec.json").read_text())
    source = Path(spec["source_filename"])
    text = source.read_text()
    spans = iter(ranges(text))
    changes = []
    for cmd in spec["commands"]:
        if cmd["type"] not in ("module", "module_definition"):
            continue
        if source.name == "inline-module.wast":
            lo, hi = 0, len(text)
        else:
            lo, hi = next((lo, hi) for first, last, lo, hi in spans
                          if first <= cmd["line"] <= last)
        binary = cmd["filename"] + (".wasm" if cmd["module_type"] == "text" else "")
        raw = (output / binary).read_bytes()
        encoded = "".join(f"\\{b:02x}" for b in raw)
        name = " $" + cmd["name"] if "name" in cmd else ""
        kind = " definition" if cmd["type"] == "module_definition" else ""
        changes.append((lo, hi, f'(module{kind}{name} binary "{encoded}")'))
    for lo, hi, replacement in reversed(changes):
        text = text[:lo] + replacement + text[hi:]
    output.mkdir(exist_ok=True, parents=True)
    file = output / source.name
    file.write_text(text)
    subprocess.run(["wasmtime", "wast", "--ignore-error-messages", "-W",
                    "gc=y,exceptions=y,tail-call=y,function-references=y", file], check=True)
    return len(changes)


if __name__ == "__main__":
    folders = sorted(Path(sys.argv[1]).glob("*/spec.json"))
    assert len(folders) == 258
    count = sum(rebuild(p.parent, Path(sys.argv[2]) / p.parent.name) for p in folders)
    print(f"Ran {len(folders)} Core 3.0 scripts with {count} rebuilt modules")
