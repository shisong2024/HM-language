"""Run from the repo root. Keep paths relative for WSL -> Windows launches."""
import os
from pathlib import Path

STDLIB = Path("test/fixtures/stdlib")


def use_fixture():
    os.environ["INTERP_STDLIB"] = STDLIB.as_posix()
    names = os.environ.get("WSLENV", "").split(":")
    os.environ["WSLENV"] = ":".join(dict.fromkeys(["INTERP_STDLIB", *filter(None, names)]))
