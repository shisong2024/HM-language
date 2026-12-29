"""Run with python3 test/check-isolation.py PATH_TO_INTERP from the repo root."""
import json
from pathlib import Path
import os
import subprocess
import sys
import tempfile

from stdlib_fixture import STDLIB

exe = Path(sys.argv[1]).resolve(strict=True)
os.environ.pop("INTERP_STDLIB", None)  # Use the instrumented copy under root/utils.
prelude = (STDLIB / "prelude.itr").read_bytes()


def run(*args, stdin=""):
    return subprocess.run([exe, *args], input=stdin, text=True, encoding="utf-8",
                          capture_output=True, cwd=root, timeout=40, check=True).stdout


def clean(output, count):
    assert not marker.exists(), "checker performed FileIO"
    assert "RAN" not in output, output[:120]
    lines = output.splitlines()
    assert len(lines) == count, [line[:100] for line in lines]
    return [json.loads(line) for line in lines]


def good(doc):
    assert not doc["diagnostics"], doc["diagnostics"]
    assert any(t["t"] == "Int" for t in doc["types"]), doc["types"]


with tempfile.TemporaryDirectory(dir=".") as tmp:
    root = Path(tmp).resolve()
    (root / "utils").mkdir()
    (root / "utils/prelude.itr").write_bytes(prelude + b'\nputStrLn "PRELUDE_RAN";\n')
    marker = root / "marker.txt"
    (root / "Leaf.itr").write_text('''module Leaf;
putStrLn "LEAF_RAN";
writeFileRaw ("marker.txt", "ok");
def x = 42;
''')
    (root / "Mid.itr").write_text('module Mid;\nimport "Leaf.itr" as L;\ndef y = L.x;\n')
    (root / "Main.itr").write_text('import "Mid.itr" as M;\nM.y;\n')
    (root / "Direct.itr").write_text('import "Leaf.itr" as L;\nL.x;\n')
    (root / "Bad.itr").write_text('module Bad;\ndef x = missingValue;\n')
    (root / "Error.itr").write_text('import "Bad.itr" as B;\nB.x;\n')
    for flag, file in [("--check-types", "Direct.itr"), ("--check-json", "Main.itr")]:
        good(clean(run(flag, file), 1)[0])
    docs = clean(run("--check-server", stdin="Main.itr\nMain.itr\nError.itr\nDirect.itr\n"), 4)
    for i in (0, 1, 3):
        good(docs[i])
    assert "missingValue" in str(docs[2]["diagnostics"]), docs[2]["diagnostics"]
    output = run("Main.itr")
    assert "PRELUDE_RAN" in output and "LEAF_RAN" in output, output[:200]
    assert marker.read_text() == "ok"
print("PASS: static imports, Prelude, server cache, diagnostics, execution control")
