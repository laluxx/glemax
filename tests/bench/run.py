#!/usr/bin/env python3
"""Three-runtime, correctness-checked embedding benchmark matrix."""
import argparse
import hashlib
import json
import os
from pathlib import Path
import platform
import shutil
import statistics
import subprocess
import time
from presentation import MatrixUI, add_options

ROOT = Path(__file__).resolve().parents[2]
BACKENDS = ("monad", "guile", "emacs")
CASES = {
    "binding-find": 20000, "cached-read": 20000, "cached-write": 20000,
    "call-retained": 20000, "call-named": 20000, "symbol-intern": 20000,
    "list-build-release": 2000, "list-walk": 5000,
    "string-create-release": 20000,
    "completion-try": 300, "completion-all": 300, "completion-exact": 300,
    "language-call": 20000, "language-nullary": 20000,
}


def expected_checksum(case, iterations):
    if case == "language-call":
        return sum(i & 255 for i in range(iterations))
    if case == "language-nullary":
        return 41 * iterations
    if case == "binding-find":
        return sum((i * 4051) & 8191 for i in range(iterations))
    if case == "cached-write":
        return iterations // 2
    value = {"cached-read": 41, "call-retained": 42, "call-named": 42,
             "symbol-intern": 13, "list-build-release": 256,
             "list-walk": 32640, "string-create-release": 64,
             "completion-try": 9, "completion-all": 100,
             "completion-exact": 1}[case]
    return value * iterations


def validate_sample(case, iterations, sample):
    if not isinstance(sample, dict):
        raise ValueError("worker did not return an object")
    for field in ("elapsed_ns", "iterations", "checksum"):
        if type(sample.get(field)) is not int:
            raise ValueError(f"missing or invalid {field}")
    if sample["elapsed_ns"] <= 0 or sample["iterations"] != iterations:
        raise ValueError("invalid elapsed time or iteration count")
    expected = expected_checksum(case, iterations)
    if sample["checksum"] != expected:
        raise ValueError(f"checksum {sample['checksum']} != {expected}")


def mark(result):
    return {"ok": "✓", "failed": "✗", "missing": "—"}[result["status"]]


def speed_gate_passed(monad, baseline):
    """A speed win requires complete measurements and a strictly lower median."""
    return (monad.get("status") == "ok" and baseline.get("status") == "ok" and
            monad["median_ns_per_op"] < baseline["median_ns_per_op"])


def positive(value):
    n = int(value)
    if n <= 0:
        raise argparse.ArgumentTypeError("must be positive")
    return n


def main(argv=None):
    parser = argparse.ArgumentParser(description=__doc__)
    add_options(parser)
    parser.add_argument("cases", nargs="*", help="case names (default: all)")
    parser.add_argument("--repeat", type=positive, default=5)
    parser.add_argument("--warmup", type=int, default=1)
    parser.add_argument("--iterations", type=positive, help="override every case's operation count")
    parser.add_argument("--timeout", type=positive, default=60)
    parser.add_argument("--json", type=Path, default=ROOT / "build/bench/latest.json")
    parser.add_argument("--allow-missing", action="store_true",
                        help="allow absent baselines; they still never receive checkmarks")
    parser.add_argument("--require-faster-than", choices=("guile", "emacs"),
                        help="fail unless Monad's median is strictly lower in every selected workload")
    args = parser.parse_args(argv)
    if args.warmup < 0 or set(args.cases) - CASES.keys():
        parser.error("invalid warmup count or unknown case name")
    selected = args.cases or list(CASES)
    commands = {
        "monad": [str(ROOT / "build/bench/monad")],
        "guile": [str(ROOT / "build/bench/guile")],
        "emacs": [os.environ.get("EMACS_BIN", "emacs"), "--batch", "-Q", "-l",
                  str(ROOT / "tests/bench/emacs.el")],
    }
    available = {b: bool(shutil.which(c[0])) for b, c in commands.items()}
    metadata = ROOT / "build/bench/build.json"
    build = json.loads(metadata.read_text()) if metadata.exists() else {"mode": "unknown"}
    available["guile"] &= build.get("guile_available", True)
    report = {
        "schema": 1, "created_unix": time.time(), "platform": platform.platform(),
        "cpu_count": os.cpu_count(), "repeat": args.repeat, "warmup": args.warmup,
        "bindings": 8192, "list_size": 256, "build": build,
        "method": "in-process operation timing; setup excluded; sequential rotating backend order",
        "scope": "dynamic C embedding, byte-compiled Elisp, Glemax native completion, compiled language call; compilation excluded",
        "guile_completion": "Guile-era Glemax C list adapter (candidate copies), not a Guile builtin",
        "language_call": "compiled identity; direct typed Monad pointer, compiled Guile closure, byte-compiled Elisp function",
        "language_nullary": "compiled nullary scalar; exact void -> i64 Monad pointer, compiled Guile closure, byte-compiled Elisp function",
        "commands": commands, "binaries": {}, "results": [],
    }
    for b, cmd in commands.items():
        if available[b] and b != "emacs":
            report["binaries"][b] = hashlib.sha256(Path(cmd[0]).read_bytes()).hexdigest()
    if available["emacs"]:
        version = subprocess.run([commands["emacs"][0], "--version"], capture_output=True,
                                 text=True, timeout=args.timeout)
        report["emacs_version"] = version.stdout.splitlines()[0] if version.stdout else "unknown"
    guile = shutil.which("guile")
    if guile:
        report["guile_version"] = subprocess.run([guile, "--version"], capture_output=True,
                                                 text=True, timeout=args.timeout).stdout.splitlines()[0]
    ui = MatrixUI(color=args.color, glyphs=args.glyphs)
    ui.header(len(selected), args.repeat, args.warmup,
              speed_baseline=args.require_faster_than)
    failed = False
    for case in selected:
        iterations = args.iterations or CASES[case]
        results = {b: {"status": "ok" if available[b] else "missing", "samples_ns": [],
                       "checksums": [], "errors": []} for b in BACKENDS}
        for round_number in range(args.warmup + args.repeat):
            offset = round_number % 3
            order = BACKENDS[offset:] + BACKENDS[:offset]
            for backend in order:
                result = results[backend]
                if result["status"] != "ok":
                    continue
                cmd = [*commands[backend], case, str(iterations)]
                try:
                    proc = subprocess.run(cmd, capture_output=True, text=True, timeout=args.timeout,
                                          cwd=ROOT, env={**os.environ, "LC_ALL": "C.UTF-8"})
                    if proc.returncode:
                        raise ValueError(f"exit {proc.returncode}: {proc.stderr[-2000:]}")
                    sample = json.loads(proc.stdout)
                    validate_sample(case, iterations, sample)
                    if round_number >= args.warmup:
                        result["samples_ns"].append(sample["elapsed_ns"])
                        result["checksums"].append(sample["checksum"])
                except (ValueError, OSError, subprocess.TimeoutExpired) as exc:
                    result["status"] = "failed"
                    result["errors"].append(str(exc))
        for result in results.values():
            samples = result["samples_ns"]
            if result["status"] == "ok":
                if len(samples) != args.repeat:
                    result["status"] = "failed"
                    result["errors"].append("incomplete measured sample set")
                else:
                    result["median_ns_per_op"] = statistics.median(samples) / iterations
                    result["min_ns_per_op"] = min(samples) / iterations
                    result["max_ns_per_op"] = max(samples) / iterations
                    result["stdev_ns_per_op"] = statistics.stdev(samples) / iterations if len(samples) > 1 else 0
        speed_gate = None
        if args.require_faster_than:
            baseline = results[args.require_faster_than]
            passed = speed_gate_passed(results["monad"], baseline)
            speed_gate = {"baseline": args.require_faster_than,
                          "passed": passed,
                          "monad_median_ns_per_op": results["monad"].get("median_ns_per_op"),
                          "baseline_median_ns_per_op": baseline.get("median_ns_per_op")}
            if not passed:
                failed = True
        ui.row(case, results)
        if speed_gate and not speed_gate["passed"]:
            ui.write(ui.paint(
                f"  speed gate failed: Monad must be strictly faster than {args.require_faster_than}",
                "red"))
        for b, result in results.items():
            for error in result["errors"]:
                # Worker stderr is untrusted terminal text; keep controls out of the report UI.
                safe_error = "".join(c if c.isprintable() or c == "\n" else "?" for c in error)
                ui.write(ui.paint(f"  {b}: {safe_error}", "red"))
            failed |= result["status"] == "failed" or (result["status"] == "missing" and not args.allow_missing)
        report["results"].append({"case": case, "iterations": iterations,
                                  "backends": results, "speed_gate": speed_gate})
    args.json.parent.mkdir(parents=True, exist_ok=True)
    args.json.write_text(json.dumps(report, indent=2) + "\n")
    ui.summary(report["results"], args.json,
               speed_baseline=args.require_faster_than)
    return int(failed)


if __name__ == "__main__":
    raise SystemExit(main())
