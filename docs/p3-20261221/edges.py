"""Compare P2 and P3 with the same P3 utils, from the P3 working directory."""
from pathlib import Path
import subprocess
import sys
import tempfile

programs = [
    'fromCode 65536;',
    'fromCode (0 - 1);',
    'uncons ""; uncons ("汉" ++ "字"); uncons (fromCode 65535);',
    'reverse []; reverse [[1,2],[3]]; reverse [true,false];',
    'match [1,2,3] with [] -> 0 | x:y:xs -> x + y | x:xs -> x;',
]
with tempfile.TemporaryDirectory(dir=".") as tmp:
    path = Path(tmp).resolve().relative_to(Path.cwd()) / "edge.itr"
    for i, source in enumerate(programs):
        path.write_text(source, encoding="utf8")
        a, b = [subprocess.run([exe, path], capture_output=True, timeout=30)
                for exe in sys.argv[1:]]
        assert (a.returncode, a.stdout, a.stderr) == (b.returncode, b.stdout, b.stderr)
        assert (a.returncode != 0) == (i < 2), (a.returncode, a.stdout[:250])
        print(source, a.returncode, a.stdout.decode().strip(), a.stderr.decode().strip())
