"""End-to-end public API, visibility, identity and lifetime tests for re-exports."""
import json
from pathlib import Path
from subprocess import run
import sys
import tempfile

from stdlib_fixture import use_fixture

use_fixture()
exe = str(Path(sys.argv[1]).resolve(strict=True))


def interp(*args, stdin="", ok=True):
    p = run([exe, *args], input=stdin, text=True, encoding="utf8", capture_output=True, timeout=75)
    assert (p.returncode == 0) == ok, (args, p.returncode, p.stdout[-800:], p.stderr[-800:])
    return p.stdout + p.stderr


def write(name, body):
    file = root / (name + ".itr")
    file.write_text(body, encoding="utf8")
    return file.as_posix()


with tempfile.TemporaryDirectory(dir=".") as tmp:
    root = Path(tmp).resolve().relative_to(Path.cwd())
    leaf = write("Leaf", """module Lib.Leaf (inc, Box, Count, Signal, Token, token, tokenInt)
data Box = Wrap { value :: Int };
type Count = Int;
effect Signal { ping :: Unit -> Int };
ability Token a = Token { token' :: a -> String } derived;
implicit def tokenInt = Token { token' = lambda x -> "yes" } :: Token Int;
def inc (x :: Int) = x + 1;
def private = 13;
""")
    one = write("One", """module One (L.inc, L.Box, L.Count, L.Signal, L.Token, L.token, L.tokenInt, local)
import "Leaf.itr" as L;
def local = L.inc 6;
""")
    facade = write("Facade", """module Facade (
    module O,
    L.inc
)
import "One.itr" as O;
import "Leaf.itr" as L;
""")
    user = write("User", """import "Facade.itr" as F;
import "Leaf.itr" as A;
def unbox (F.Wrap n) = n;
def call x = handle F.Signal in F.ping Unit with { return y -> y; ping u k -> k x };
def box = F.Wrap { value = F.inc 2 } :: A.Box;
(unbox box, F.local, call 9, F.token 7, A.token 8, F.inc 1 :: F.Count);
""")
    out = interp(user)
    assert '(3, 7, 9, "yes", "yes", 2)' in out, out[-900:]
    doc = json.loads(interp("--check-json", user))
    assert not doc["diagnostics"], doc["diagnostics"]
    assert {"F.inc", "F.token", "F.Wrap"} <= {s["name"] for s in doc["symbols"]}
    assert any(ev["selected"] == "Lib.Leaf.tokenInt" for ev in doc["resolutions"])
    bare = write("Bare", """import "Facade.itr" as F (inc, Box, Wrap, Count) unqualified;
def b = Wrap { value = inc 1 } :: Box;
b.value :: Count;
""")
    assert "Value: 2" in interp(bare)
    write("Only", 'module Only (module L)\nimport "Leaf.itr" as L (inc);\n')
    write("Hidden", 'module Hidden (module L)\nimport "Leaf.itr" as L hiding (inc, tokenInt);\n')
    write("Ordinary", 'module Ordinary\nimport "Leaf.itr" as L;\ndef local = L.inc 2;\n')
    write("Other", 'module Other\ndef inc = 12;\n')
    bad = []
    for i, (header, imports, msg) in enumerate([
        ("L.private", "", "not visible"),
        ("L.inc", " hiding (inc)", "not visible"),
        ("L.tokenInt", " (inc)", "not visible"),
        ("module Missing", "", "unknown module alias"),
        ("module L, module X", "", "conflicting exports"),
        ("module L, inc", "", "conflicting exports"),
    ]):
        path = write("Bad" + str(i), f'module Bad ({header})\nimport "Leaf.itr" as L{imports};\n'
                     'import "Other.itr" as X;\ndef inc = 4;\n')
        bad.append((path, msg))
    for i, (mod, name) in enumerate([("Only", "token"), ("Hidden", "inc"), ("Ordinary", "inc")]):
        path = write("Blocked" + str(i), f'import "{mod}.itr" as X ({name});\n')
        bad.append((path, "does not export"))
    requests = [user] + [file for file, _ in bad] + [user]
    docs = list(map(json.loads, interp("--check-server", stdin="\n".join(requests)+"\n").splitlines()))
    assert len(docs) == len(requests) and docs[0] == docs[-1] and not docs[0]["diagnostics"]
    for (_, msg), result in zip(bad, docs[1:-1], strict=True):
        assert msg in str(result["diagnostics"]), (msg, result["diagnostics"])
    assert "not visible" in interp(bad[0][0], ok=False)
    out = interp(stdin=f'''import "{facade}" as F;
import "{leaf}" as A;
F.token 4;
:unimport A
F.token 4;
:reload
F.inc 3;
import "{leaf}" as A;
:unimport F
A.token 4;
A.inc 5;
:unimport A
:t A.inc
:q
''')
    assert out.count('Value: "yes"') == 3 and 'Value: 4' in out and 'Value: 6' in out, out
    assert 'unbound variable' in out and 'Import Error' not in out, out
    out = interp(stdin=f'''import "{one}" as O (inc) unqualified;
:reload
inc 41;
:unimport O
:t inc
:q
''')
    assert "Value: 42" in out and "unbound variable" in out, out

    # An external alias may coincide with the private import of the facade.
    # Even a one-segment canonical name must not become a second import path.
    simple = write("Simple", """module Simple
def plusOne x = x + 1;
data Row = Row { key :: Int };
""")
    table = write("Table", 'module Table (module S)\nimport "Simple.itr" as S;\n')
    out = interp(stdin=f'''import "{table}" as S;
S.plusOne 8;
Simple.plusOne 10;
import "{simple}" as P hiding (plusOne);
P.plusOne 12;
S.plusOne 14;
:unimport P
(S.Row {{ key = 5 }}).key;
:q
''')
    assert out.count("unbound variable") == 2 and "Value: 9" in out and "Value: 15" in out, out
    assert "Value: 5" in out, out

    write("Op", """module Op
def (+++) (x :: Int) y = x + y;
infixl 6 +++;
""")
    write("OpPublic", 'module OpPublic (O.(+++))\nimport "Op.itr" as O;\n')
    ops = write("Ops", 'import "OpPublic.itr" as B;\nimport "Op.itr" as O;\n1 +++ 2;\n')
    assert "Value: 3" in interp(ops)

    # A valid chain must retain the effect identity, record constructors,
    # and implicit candidates even with no direct import of the leaf.
    only = write("FacadeOnly", """import "Facade.itr" as F;
def read (F.Wrap { value = n }) = n;
def invoke u = handle F.Signal in F.ping Unit with { return n -> n; ping x k -> k 5 };
(read (F.Wrap { value = 1 }), invoke Unit, F.token 7);
""")
    assert '(1, 5, "yes")' in interp(only)
    # Changing the import route must not return a memoized alias.
    alt = write("Alt", 'import "Facade.itr" as Fresh;\nFresh.inc 2;\n')
    docs = [json.loads(line) for line in interp("--check-server",
            stdin=f"{user}\n{alt}\n{user}\n").splitlines()]
    assert all(not j["diagnostics"] for j in docs) and docs[0] == docs[2]
    assert "Fresh.inc" in {s["name"] for s in docs[1]["symbols"]}

print("PASS named and module exports, identity, visibility, collisions, editor, reload and unload")
