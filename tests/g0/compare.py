#!/usr/bin/env python3
"""Replay one frozen G0 fixture against two isolated Glemax executables."""

from __future__ import annotations

import difflib
import os
import pathlib
import re
import subprocess
import sys


ROOT = pathlib.Path(__file__).resolve().parents[2]
RUNNER = ROOT / "tests/g0/run.sh"
RESULT_BLOCK = re.compile(r"^>>>BEGIN<<<\n(.*?)\n>>>END<<<$", re.MULTILINE | re.DOTALL)
RUNTIMES = ("REFERENCE", "CANDIDATE")


def runtime_environment(name: str) -> dict[str, str]:
    binary_key = f"G0_{name}_BIN"
    core_key = f"G0_{name}_CORE"
    binary = os.environ.get(binary_key)
    core = os.environ.get(core_key)
    if not binary or not core:
        raise ValueError(f"set both {binary_key} and {core_key}")

    env = os.environ.copy()
    env["GLEMAX_BIN"] = binary
    env["MONAD_CORE"] = core
    library_path = os.environ.get(f"G0_{name}_LD_LIBRARY_PATH")
    if library_path is not None:
        env["LD_LIBRARY_PATH"] = library_path
    return env


def run_fixture(name: str, fixture: str) -> list[str]:
    result = subprocess.run(
        [str(RUNNER), fixture],
        cwd=ROOT,
        env=runtime_environment(name),
        check=False,
        capture_output=True,
        text=True,
    )
    if result.returncode:
        sys.stderr.write(f"{name.lower()} run failed with status {result.returncode}\n")
        sys.stderr.write(result.stdout)
        sys.stderr.write(result.stderr)
        raise RuntimeError(f"{name.lower()} fixture run failed")

    blocks = [block.strip() for block in RESULT_BLOCK.findall(result.stdout)]
    if not blocks:
        raise RuntimeError(f"{name.lower()} run produced no G0 result blocks")
    return blocks


def main() -> int:
    if len(sys.argv) != 2:
        print(f"usage: {sys.argv[0]} FIXTURE", file=sys.stderr)
        return 2

    fixture = sys.argv[1]
    try:
        reference = run_fixture("REFERENCE", fixture)
        candidate = run_fixture("CANDIDATE", fixture)
    except (ValueError, RuntimeError) as error:
        print(error, file=sys.stderr)
        return 2

    if reference != candidate:
        diff = difflib.unified_diff(
            reference,
            candidate,
            fromfile="reference",
            tofile="candidate",
            lineterm="",
        )
        print("\n".join(diff), file=sys.stderr)
        return 1

    print(f"G0 {fixture}: {len(reference)} result block(s) match")
    for block in reference:
        print(block)
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
