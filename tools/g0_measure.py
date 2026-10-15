#!/usr/bin/env python3
"""Collect serial Linux process-tree CPU and peak-RSS samples for G0 fixtures."""

from __future__ import annotations

import argparse
import hashlib
import os
import pathlib
import platform
import subprocess
import sys
import tempfile
import time


ROOT = pathlib.Path(__file__).resolve().parents[1]
FIXTURES = (
    "point",
    "undo-properties",
    "markers",
    "api-arity",
    "keychord",
    "words",
    "scroll",
    "startup",
)


def sha256(path: pathlib.Path) -> str:
    digest = hashlib.sha256()
    with path.open("rb") as source:
        for block in iter(lambda: source.read(1024 * 1024), b""):
            digest.update(block)
    return digest.hexdigest()


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--repeats", type=int, default=2)
    parser.add_argument("--fixtures", nargs="+", choices=FIXTURES, default=FIXTURES)
    parser.add_argument("--output", type=pathlib.Path)
    parser.add_argument("--log-dir", type=pathlib.Path)
    args = parser.parse_args()

    if platform.system() != "Linux":
        parser.error("process-tree peak RSS units are defined here for Linux only")
    binary_value = os.environ.get("GLEMAX_BIN")
    core_value = os.environ.get("MONAD_CORE")
    if not binary_value or not core_value:
        parser.error("set GLEMAX_BIN and MONAD_CORE to the measured runtime pair")
    binary = pathlib.Path(binary_value).resolve()
    if not binary.is_file() or not os.access(binary, os.X_OK):
        parser.error(f"GLEMAX_BIN is not executable: {binary}")
    if not pathlib.Path(core_value).is_dir():
        parser.error(f"MONAD_CORE is not a directory: {core_value}")
    if args.repeats < 1:
        parser.error("--repeats must be positive")

    output = args.output.open("w", encoding="utf-8") if args.output else sys.stdout
    log_dir = args.log_dir or (
        args.output.with_suffix(args.output.suffix + ".logs")
        if args.output
        else pathlib.Path(tempfile.mkdtemp(prefix="glemax-g0-measure-logs."))
    )
    log_dir.mkdir(parents=True, exist_ok=True)
    failures: list[tuple[str, int, int, pathlib.Path]] = []
    try:
        output.write(f"# date_utc\t{time.strftime('%Y-%m-%dT%H:%M:%SZ', time.gmtime())}\n")
        output.write(f"# binary\t{binary}\n")
        output.write(f"# binary_sha256\t{sha256(binary)}\n")
        output.write(f"# core\t{pathlib.Path(core_value).resolve()}\n")
        output.write("# cache\tfresh temporary MONAD_CORE_CACHE per fixture run\n")
        output.write("# filesystem_cache\tunspecified; samples run serially\n")
        output.write("fixture\trepetition\twall_s\tuser_s\tsystem_s\tpeak_rss_kib\texit\n")

        environment = os.environ.copy()
        runner = ROOT / "tests/g0/run.sh"
        for repetition in range(1, args.repeats + 1):
            for fixture in args.fixtures:
                start = time.monotonic()
                log_path = log_dir / f"{fixture}-{repetition}.log"
                with log_path.open("wb") as log:
                    process = subprocess.Popen(
                        [str(runner), fixture],
                        cwd=ROOT,
                        env=environment,
                        stdout=log,
                        stderr=subprocess.STDOUT,
                    )
                    _, status, usage = os.wait4(process.pid, 0)
                    process.returncode = os.waitstatus_to_exitcode(status)
                    elapsed = time.monotonic() - start
                    row = (
                        f"{fixture}\t{repetition}\t{elapsed:.3f}\t"
                        f"{usage.ru_utime:.3f}\t{usage.ru_stime:.3f}\t"
                        f"{usage.ru_maxrss}\t{process.returncode}\n"
                    )
                    output.write(row)
                    output.flush()
                    if process.returncode:
                        failures.append((fixture, repetition, process.returncode, log_path))
                        print(
                            f"{fixture} repetition {repetition} exited "
                            f"{process.returncode}; see {log_path}",
                            file=sys.stderr,
                        )
    finally:
        if args.output:
            output.close()
    return 1 if failures else 0


if __name__ == "__main__":
    raise SystemExit(main())
