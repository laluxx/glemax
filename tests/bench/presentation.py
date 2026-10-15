"""Terminal presentation only: correctness and measurements stay in the runners."""
import os
import re
import sys

BACKENDS = ("monad", "guile", "emacs")
ANSI = re.compile(r"\x1b\[[0-9;]*m")


def strip_ansi(text):
    return ANSI.sub("", text)


def color_enabled(mode, tty, env):
    if mode != "auto":
        return mode == "always"
    if "NO_COLOR" in env or env.get("TERM") == "dumb":
        return False
    return tty or env.get("FORCE_COLOR", env.get("CLICOLOR_FORCE", "0")) not in ("", "0")


def add_options(parser):
    parser.add_argument("--color", choices=("auto", "always", "never"), default="auto")
    parser.add_argument("--no-color", dest="color", action="store_const", const="never")
    parser.add_argument("--glyphs", choices=("unicode", "ascii"), default="unicode")


class MatrixUI:
    def __init__(self, stream=None, *, color="auto", glyphs="unicode"):
        self.stream = stream if stream is not None else sys.stdout
        self.color = color_enabled(color, self.stream.isatty(), os.environ)
        self.ascii = glyphs == "ascii"

    def paint(self, text, tone):
        codes = {"green": "32", "red": "31", "yellow": "33", "cyan": "36",
                 "bold": "1", "dim": "2"}
        return f"\x1b[{codes[tone]}m{text}\x1b[0m" if self.color else text

    def write(self, text=""):
        print(text, file=self.stream, flush=True)

    def status(self, status):
        glyph = ({"ok": "+", "failed": "x", "missing": "-", "skipped": "-"} if self.ascii
                 else {"ok": "✓", "failed": "✗", "missing": "—", "skipped": "—"})[status]
        tone = {"ok": "green", "failed": "red", "missing": "yellow", "skipped": "dim"}[status]
        return self.paint(glyph, tone)

    def duration(self, ns):
        if ns < 1000:
            return f"{ns:.1f} ns"
        if ns < 1000000:
            return f"{ns / 1000:.1f} {'us' if self.ascii else 'µs'}"
        return f"{ns / 1000000:.2f} ms"

    def header(self, cases, repeat, warmup, *, speed_baseline=None):
        self.write(self.paint("Glemax · runtime performance laboratory" if not self.ascii
                              else "Glemax | runtime performance laboratory", "bold"))
        self.write(f"{cases} workloads | {repeat} measured samples | {warmup} warmup | median per operation")
        self.write(self.paint("Checks validate results; medians are a separate measurement.", "dim"))
        if speed_baseline:
            self.write(self.paint(
                f"Speed gate: Monad must strictly beat {speed_baseline} in every workload.",
                "dim"))
        self.write()
        self.write(f"{'Workload':<27} {'[M G E]':<9} {'Monad':>12} {'Guile':>12} {'Emacs':>12}   {'Monad vs G / E':<18} {'CV max':>7}")
        self.write(self.paint(("-" if self.ascii else "─") * 116, "dim"))

    def row(self, case, results):
        times = [r["median_ns_per_op"] for r in results.values() if r["status"] == "ok"]
        fastest = min(times) if times else None
        cells = []
        for b in BACKENDS:
            r = results[b]
            if r["status"] == "ok":
                cell = f"{self.duration(r['median_ns_per_op']):>12}"
                cells.append(self.paint(cell, "green") if r["median_ns_per_op"] == fastest else cell)
            else:
                cells.append(self.paint(f"{r['status']:>12}", "red" if r["status"] == "failed" else "yellow"))
        ratios = []
        for b in BACKENDS[1:]:
            if results["monad"]["status"] == results[b]["status"] == "ok":
                ratio = results[b]["median_ns_per_op"] / results["monad"]["median_ns_per_op"]
                ratios.append(self.paint(f"{ratio:6.2f}x", "green" if ratio >= 1 else "yellow"))
            else:
                ratios.append(f"{'n/a':>7}")
        noise = max((r.get("stdev_ns_per_op", 0) / r["median_ns_per_op"] * 100
                     for r in results.values() if r["status"] == "ok"), default=0)
        cv = f"{noise:6.1f}%" if times else f"{'n/a':>7}"
        if noise > 10:
            cv = self.paint(cv, "yellow")
        marks = " ".join(self.status(results[b]["status"]) for b in BACKENDS)
        self.write(f"{case:<27} [{marks}]   {' '.join(cells)}   {' / '.join(ratios)}  {cv}")

    def summary(self, rows, path, *, speed_baseline=None):
        statuses = [r["status"] for row in rows for r in row["backends"].values()]
        self.write()
        text = f"{statuses.count('ok')} checked | {statuses.count('failed')} failed | {statuses.count('missing')} missing"
        self.write(self.paint(text, "green" if set(statuses) == {"ok"} else "yellow"))
        if speed_baseline:
            gates = [row.get("speed_gate") for row in rows]
            passed = sum(bool(gate and gate["passed"]) for gate in gates)
            total = len(gates)
            self.write(self.paint(
                f"Strict speed gate vs {speed_baseline}: {passed}/{total} workloads won.",
                "green" if passed == total else "red"))
        self.write("Ratio = baseline / Monad: >1 means Monad faster. Green time = lowest median in that row.")
        self.write("CV = sample standard deviation / median; >10% is noisy. One sample cannot estimate variability.")
        self.write("Timing includes workload loop/allocation/reclamation; setup excluded. Speed gates compare this host's medians.")
        self.write(self.paint(f"Raw samples and provenance: {path}", "cyan"))
