"""Exercise the editor protocol and REPL against a built interpreter."""
import json
from pathlib import Path
import subprocess
import sys
import tempfile

from stdlib_fixture import use_fixture

use_fixture()
exe = Path(sys.argv[1]).resolve(strict=True)


def run(*args, stdin=""):
    return subprocess.run([exe, *args], input=stdin, text=True, encoding="utf-8",
                          capture_output=True, timeout=60, check=True).stdout


defs = '''def renderPair x y = (show x, show y);
def custom = Show { show' = lambda x -> "custom" } :: Show Int;
'''
with tempfile.TemporaryDirectory(dir=".") as tmp:
    path = Path(tmp).resolve().relative_to(Path.cwd()) / "probe.itr"
    path.write_text(defs + '''renderPair @{show0 = custom} 1 2;
show [Just 1];
data Ticket = Ticket Int;
show [Just (Ticket 1)];
def local map = map 1;
''', encoding="utf-8")
    doc = json.loads(run("--check-json", str(path)))
    assert doc["version"] == 2
    sym = next(s for s in doc["symbols"] if s["name"] == "renderPair")
    assert [s["name"] for s in sym["slots"]] == ["show0", "show1"], sym
    assert "show0" in sym["full"] and "show0" not in sym["display"], sym
    assert any(t["sl"] == 7 and t["sc"] == 17 and t["symbol"] is None for t in doc["types"])
    assert any(t["symbol"] == "renderPair" for t in doc["types"])
    evs = doc["resolutions"]
    assert {(r["slot"], r["selected"], r["source"]) for r in evs if r["sl"] == 3} == {
        ("show0", "custom", "explicit"), ("show1", "showInt", "automatic")}
    tree = next(r for r in evs if r["sl"] == 4)
    for name in ["showList", "showMaybe", "showInt"]:
        assert tree["selected"] == name, tree
        tree = next(iter(tree["children"]), None)
    assert tree is None
    err, = doc["diagnostics"]
    assert (err["sl"], err["code"], err["severity"]) == (6, "E0301", "error"), err
    assert all(x in err["msg"] for x in ["Show Ticket", "showList", "showMaybe"]), err
    # Check the exact name ranges used by VS Code, independently of the
    # constructor with the same spelling and of generated ability definitions.
    sized = """module Test
ability Sized f = Sized { size' :: f a -> Int };
implicit def sizedList = Sized { size' = length } :: Sized [a];
"""
    path.write_text(sized)
    d = json.loads(run("--check-json", str(path)))
    err, = d["diagnostics"]
    assert err["code"] == "E0201" and (err["sl"],err["sc"],err["el"],err["ec"]) == (3,14,3,23), err
    assert d["kinds"][0]["kind"] == "(Type -> Type) -> Type"
    path.write_text(sized.replace("Sized [a]", "Sized List") + "data T a = T a;\n")
    d = json.loads(run("--check-server", stdin=str(path)+"\n"))
    assert not d["diagnostics"], d["diagnostics"]
    assert d["kinds"][-1] == dict(sl=4, sc=6, el=4, ec=7, name="T", kind="Type -> Type")
    assert any(s["name"] == "T" and s["display"] == "a -> T a" for s in d["symbols"])
    path.write_text(sized.replace("implicit def sizedList", "def good = 1; implicit def -- note\n  sizedList"))
    err, = json.loads(run("--check-types", str(path)))["diagnostics"]
    assert (err["sl"], err["sc"], err["ec"]) == (4,3,12), err
    # Same spelling in type and term positions must not share a hover.
    refs = """data Elem a = E a;
data F a = F a;
def ordList = Ord { cmp' = lambda u v -> EQ } :: Ord (List a);
def ordElem = Ord { cmp' = lambda u v -> EQ } :: Ord (Elem a);
def ordF = Ord { cmp' = lambda u v -> EQ } :: Ord (F a);
def value = F true :: F Bool;
type Apply f a = f a;
def sample = "List :: F"; -- List
"""
    path.write_text(refs)
    d = json.loads(run("--check-json", str(path)))
    assert not d["diagnostics"], d["diagnostics"]
    kinds = {}
    for k in d["kinds"]:
        line = refs.splitlines()[k["sl"] - 1]
        assert k["sl"] == k["el"] and line[k["sc"]-1:k["ec"]-1] == k["name"], k
        kinds.setdefault(k["sl"], []).append((k["name"], k["kind"]))
    for ln, name in enumerate(["List", "Elem", "F"], 3):
        assert kinds[ln] == [("Ord", "Type -> Type"), (name, "Type -> Type")], kinds
    assert kinds[6] == [("F", "Type -> Type"), ("Bool", "Type")], kinds
    assert kinds[7] == [("Apply", "(Type -> Type) -> Type -> Type")] and 8 not in kinds, kinds
    path.write_text('import Container.Functor as F;\ndef bad (x :: F.Functor Int) = x;\n')
    d = json.loads(run("--check-types", str(path)))
    assert ("F.Functor", "(Type -> Type) -> Type") in [(k["name"], k["kind"]) for k in d["kinds"]]
    kind, = d["diagnostics"]
    assert kind["code"] == "E0201" and "got Type" in kind["msg"], kind

    # A Stream's runner permits Yield. The callback may use less, or emit
    # extra output of the mapped type, but cannot perform unrelated effects.
    stream = """effect Yield a { yield :: a -> Unit };
data Stream a = Stream { run :: Unit -> {Yield a} Unit };
def mapS f (Stream s) = Stream (lambda u -> handle Yield a in s Unit with {
    return _ -> Unit; yield x res -> do { yield (f x); res Unit } });
def collectS (Stream s) = handle Yield a in s Unit with {
    return u -> []; yield x res -> x: res Unit };
def inputS = Stream (lambda u -> yield (1 :: Int));
def extra (x :: Int) = do { yield false; x == 1 };
collectS (mapS (lambda x -> x == 1) inputS);
collectS (mapS extra inputS);
"""
    path.write_text(stream)
    output = run(str(path))
    assert "Value: [true]" in output and "Value: [false, true]" in output, output
    path.write_text(stream + 'mapS (lambda x -> do { putStrLn "x"; x }) inputS;\n')
    d = json.loads(run("--check-json", str(path)))
    sym = next(s for s in d["symbols"] if s["name"] == "mapS")
    assert sym["display"] == "(a -> {Yield b} b) -> Stream a -> Stream b", sym
    err, = d["diagnostics"]
    assert "Effect mismatch" in err["msg"] and "Console" in err["msg"], err

out = run(stdin='''import Container.Functor as F;
:kind F.Functor
:type-full F.Functor
:instances Show
:resolve Show [Maybe Int]
:resolve Show a
:explain putStrLn "SHOULD_NOT_RUN"
''' + defs + ''':info renderPair
:explain renderPair @{show0 = custom} 1 2
renderPair @{show0 = custom} 1 2;
show @{s = showList @{show0 = custom}} [1,2];
show [1,2];
:q
''')
for part in ["(Type -> Type) -> Type", "forall f. (forall a b. (a -> b) -> f a -> f b)",
             "showList :: forall", "show0 = showMaybe", "show0 = showInt", "closed type",
             "@{show1 = ...}", "show0 = custom : Show Int (explicit)",
             'Value: ("custom", "2")', 'Value: "[custom,custom]"', 'Value: "[1,2]"']:
    assert part in out, (part, out)
assert "SHOULD_NOT_RUN" not in out
out = run(stdin=":type-full id :: Int -> Int\n:t id :: Bool\n:q\n")
assert "Int -> Int" in out and "Type Error" in out, out
print("PASS editor JSON, scoped types, kind errors, resolution trees, explicit slots and REPL")
