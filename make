#!/usr/bin/env python3
"""Project-local Python entry point; GNU Make remains the target backend."""

from __future__ import annotations

import os
import subprocess
import sys
from pathlib import Path


ROOT = Path(__file__).resolve().parent


def main(argv: list[str]) -> int:
    if argv in (["-h"], ["--help"]):
        print(
            "Usage: ./make [build|TARGET] [make arguments ...]\n"
            "\n"
            "  ./make             Build the default target (all)\n"
            "  ./make build       Build the editor\n"
            "  ./make test        Run the full headless suite\n"
            "  ./make clean       Remove all project build outputs\n"
            "  ./make TARGET      Run any existing GNU Make target\n"
            "\n"
            "GNU Make remains available directly; every target and option is forwarded."
        )
        return 0

    forwarded = list(argv) or ["all"]
    if forwarded[0] == "build":
        forwarded[0] = "all"

    make = os.environ.get("MAKE", "make")
    return subprocess.run([make, *forwarded], cwd=ROOT, check=False).returncode


if __name__ == "__main__":
    raise SystemExit(main(sys.argv[1:]))
