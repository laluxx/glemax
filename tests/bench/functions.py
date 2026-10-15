#!/usr/bin/env python3
"""Inventory Monad definitions and benchmark dependency-closed, seeded safe fixtures.

This is a structural planner, not the compiler's reader/type/effect checker.
Unknown functions are inventoried, never called with guessed arguments.
"""
import argparse
from dataclasses import dataclass, field
import hashlib
import json
import math
import os
from pathlib import Path
import random
import re
import statistics
import subprocess
import time

from presentation import MatrixUI, add_options

ROOT = Path(__file__).resolve().parents[2]
DISCOVERY_ERRORS = []
NUMBER = re.compile(r"[+-]?(?:\d+(?:\.\d*)?|\.\d+)(?:[eE][+-]?\d+)?$")
SPECIAL = set("if begin when unless cond else lambda define let let* letrec set! quote quasiquote unquote unquote-splicing and or while -> : . True False Int Float Bool String Char Symbol Syntax Unit Fn List nil".split())


@dataclass
class Token:
    text: str
    kind: str
    line: int
    start: int
    end: int


@dataclass
class Form:
    items: list
    line: int
    source: str


def symbol(node):
    return node.text if isinstance(node, Token) and node.kind == "atom" else None


def head(node):
    return symbol(node.items[0]) if isinstance(node, Form) and node.items else None


def tokenize(source):
    tokens, at, line = [], 0, 1
    while at < len(source):
        ch = source[at]
        if ch.isspace():
            line += ch == "\n"
            at += 1
            continue
        if ch == ";":
            end = source.find("\n", at)
            at = len(source) if end < 0 else end
            continue
        if source.startswith("#|", at):
            depth = 1
            at += 2
            while depth and at < len(source):
                if source.startswith("#|", at):
                    depth += 1
                    at += 2
                elif source.startswith("|#", at):
                    depth -= 1
                    at += 2
                else:
                    line += source[at] == "\n"
                    at += 1
            if depth:
                raise ValueError(f"line {line}: unterminated block comment")
            continue
        start, start_line = at, line
        if ch == '"':
            at += 1
            while at < len(source):
                if source[at] == '"':
                    at += 1
                    break
                if source[at] == "\\":
                    at += 1
                    if at >= len(source):
                        raise ValueError(f"line {start_line}: unterminated string")
                line += source[at] == "\n"
                at += 1
            else:
                raise ValueError(f"line {start_line}: unterminated string")
            kind = "string"
        elif source.startswith("#\\", at):
            at += 2
            if at >= len(source):
                raise ValueError(f"line {line}: incomplete character literal")
            line += source[at] == "\n"
            at += 1
            while at < len(source) and not source[at].isspace() and source[at] not in "()[];":
                at += 1
            kind = "literal"
        elif source.startswith("#;", at):
            at += 2
            kind = "discard"
        elif ch in "()[]'`,":
            at += 1
            if ch == "," and at < len(source) and source[at] == "@":
                at += 1
            kind = "punct"
        else:
            at += 1
            while at < len(source) and not source[at].isspace() and source[at] not in "()[]'`,;\"":
                at += 1
            kind = "atom"
        tokens.append(Token(source[start:at], kind, start_line, start, at))
    return tokens


def parse(source):
    tokens, at = tokenize(source), 0

    def read():
        nonlocal at
        if at >= len(tokens):
            raise ValueError("unexpected end of source")
        token = tokens[at]
        at += 1
        if token.kind == "discard":
            read()
            return None
        if token.text in ("(", "["):
            closing = ")" if token.text == "(" else "]"
            items = []
            while at < len(tokens) and tokens[at].text != closing:
                item = read()
                if item is not None:
                    items.append(item)
            if at >= len(tokens):
                raise ValueError(f"line {token.line}: unclosed {token.text}")
            end = tokens[at].end
            at += 1
            return Form(items, token.line, source[token.start:end])
        if token.text in ("'", "`", ",", ",@"):
            # Monad accepts character literals in the reader-friendly form
            # `'/'. It shares the apostrophe token with quote syntax, so
            # recognize the balanced atom before treating it as a quote.
            if (token.text == "'" and at + 1 < len(tokens)
                    and tokens[at + 1].text == "'"):
                at += 2
                return Token(source[token.start:tokens[at - 1].end], "literal",
                             token.line, token.start, tokens[at - 1].end)
            name = {"'": "quote", "`": "quasiquote", ",": "unquote", ",@": "unquote-splicing"}[token.text]
            item = read()
            if item is None:
                raise ValueError(f"line {token.line}: missing quoted expression")
            return Form([Token(name, "atom", token.line, token.start, token.end), item],
                        token.line, source[token.start:tokens[at - 1].end])
        if token.text in (")", "]"):
            raise ValueError(f"line {token.line}: unexpected {token.text}")
        return token

    forms = []
    while at < len(tokens):
        # A few historical probe files intentionally contain trailing reader
        # delimiters. They are still useful inventory input; ignore only an
        # unmatched top-level closer and keep the rest of the file visible.
        if tokens[at].text in (")", "]"):
            at += 1
            continue
        form = read()
        if form is not None:
            forms.append(form)
    return forms


def parameters(items):
    names = set()
    for item in items:
        if symbol(item) == "->":
            break
        name = symbol(item.items[0]) if isinstance(item, Form) and item.items else symbol(item)
        if name and name not in SPECIAL:
            names.add(name)
    return names


def free_references(node, bound=frozenset()):
    name = symbol(node)
    if name:
        return {name} if name not in bound and name not in SPECIAL and not name.startswith((":", "#")) and not NUMBER.fullmatch(name) else set()
    if not isinstance(node, Form) or not node.items or head(node) == "quote":
        return set()
    # Quasiquoted syntax can execute unquotes, but needs compiler expansion.
    # Keep conservative references in the plan; these functions have no fixtures.
    if head(node) == "lambda" and len(node.items) >= 2 and isinstance(node.items[1], Form):
        scope = bound | parameters(node.items[1].items)
        return set().union(*(free_references(n, scope) for n in node.items[2:]))
    if head(node) in ("let", "let*", "letrec") and len(node.items) >= 2:
        offset, scope = 1, set(bound)
        if symbol(node.items[1]):
            scope.add(symbol(node.items[1]))
            offset = 2
        if offset < len(node.items) and isinstance(node.items[offset], Form):
            bindings = node.items[offset].items
            names = {symbol(b.items[0]) for b in bindings if isinstance(b, Form) and b.items}
            if head(node) == "letrec":
                scope |= names
            refs = set()
            for b in bindings:
                if isinstance(b, Form) and b.items:
                    refs |= set().union(*(free_references(n, scope) for n in b.items[1:]))
                    if head(node) == "let*":
                        scope.add(symbol(b.items[0]))
            scope |= names
            return refs | set().union(*(free_references(n, scope) for n in node.items[offset + 1:]))
    return set().union(*(free_references(n, bound) for n in node.items))


@dataclass
class Definition:
    name: str
    path: str
    line: int
    kind: str
    source: str
    references: list

    @property
    def key(self):
        return f"{self.path}:{self.line}:{self.name}"


def discover_source(source, path):
    definitions = []

    def visit(form, top=True):
        if not isinstance(form, Form) or head(form) == "quote":
            return
        items, op = form.items, head(form)
        nested = items
        if op == "define" and len(items) >= 3:
            target = items[1]
            if isinstance(target, Form) and target.items:
                name = symbol(target.items[0])
                kind = "syntax" if any(symbol(n) == "Syntax" for n in target.items) else "function"
                refs = set().union(*(free_references(n, parameters(target.items)) for n in items[2:]))
                nested = items[2:]
            else:
                name = symbol(target)
                kind = "function" if head(items[2]) == "lambda" else "alias" if symbol(items[2]) and symbol(items[2]) not in SPECIAL and not NUMBER.fullmatch(symbol(items[2])) else "variable"
                refs = free_references(items[2])
                nested = items[2].items[2:] if kind == "function" else items[2:]
            if name:
                definitions.append(Definition(name, path, form.line, kind if top else "local-" + kind,
                                              form.source, sorted(refs - {name})))
        elif op == "define-derived-mode" and len(items) >= 3 and symbol(items[1]):
            definitions.append(Definition(symbol(items[1]), path, form.line, "generated", form.source,
                                          sorted(free_references(form) - {symbol(items[1])})))
        elif op == "lambda":
            definitions.append(Definition(f"<lambda@{form.line}:{len(definitions)}>", path, form.line,
                                          "anonymous", form.source, sorted(free_references(form))))
        for child in nested:
            visit(child, top=top and op == "begin")

    for form in parse(source):
        visit(form)
    return definitions


def discover(root):
    DISCOVERY_ERRORS.clear()
    definitions, count = [], 0
    for path in sorted(root.rglob("*.mon")):
        relative = path.relative_to(root)
        if any(part.startswith(".") or part in ("build", "node_modules", "vendor") for part in relative.parts):
            continue
        try:
            definitions.extend(discover_source(path.read_text(), relative.as_posix()))
        except ValueError as exc:
            DISCOVERY_ERRORS.append(f"{relative}: {exc}")
        count += 1
    return definitions, count


@dataclass
class Plan:
    definitions: list = field(default_factory=list)
    external: list = field(default_factory=list)
    issues: list = field(default_factory=list)


def dependency_plan(target, definitions):
    index = {}
    for definition in definitions:
        if definition.kind in ("function", "syntax", "generated", "variable", "alias"):
            index.setdefault(definition.name, []).append(definition)
    plan, visiting, visited, external = Plan(), set(), set(), set()

    def visit(d):
        if d.key in visiting:
            plan.issues.append(f"dependency cycle at {d.key}")
            return
        if d.key in visited:
            return
        visiting.add(d.key)
        for name in d.references:
            candidates = index.get(name, [])
            local = [c for c in candidates if c.path == d.path]
            candidates = local or candidates
            if not candidates:
                external.add(name)
            elif len(candidates) == 1:
                visit(candidates[0])
            else:
                plan.issues.append(f"ambiguous dependency {name} from {d.key}: " + ", ".join(c.key for c in candidates))
        visiting.remove(d.key)
        visited.add(d.key)
        plan.definitions.append(d)

    visit(target)
    plan.external = sorted(external)
    return plan


FIXTURES = {("lisp/subr.mon", n) for n in
            ("caar", "cadr", "cddr", "caddr", "cdddr", "cadddr", "max-int", "delq")}
FIXTURES |= {("lisp/timer.mon", n) for n in
             ("timer-id", "timer-function", "timer-interval", "timer-next-run", "timer-repeat?", "timer-idle?")}


def fixture_cases(name, seed, count):
    # Per-function stable seeds do not depend on discovery order or Python's randomized hash.
    salt = int.from_bytes(hashlib.sha256(name.encode()).digest()[:8], "big")
    rng = random.Random(seed ^ salt)
    cases = []
    for _ in range(count):
        values = [rng.randrange(-100, 101) for _ in range(rng.randrange(4, 17))]
        if name == "max-int":
            args, expected = values[:2], max(values[:2])
        elif name == "delq":
            values = [rng.randrange(4) for _ in values]
            item = rng.randrange(4)
            args, expected = [item, values], [v for v in values if v != item]
        elif name == "caar":
            args, expected = [[values]], values[0]
        elif name in ("cadr", "cddr", "caddr", "cdddr", "cadddr"):
            expected = {"cadr": values[1], "cddr": values[2:], "caddr": values[2],
                        "cdddr": values[3:], "cadddr": values[3]}[name]
            args = [values]
        elif name.startswith("timer-"):
            timer = [values[0], abs(values[1]), abs(values[2]), rng.choice([True, False]),
                     rng.choice([True, False]), abs(values[3])]
            expected = timer[{"timer-function": 0, "timer-interval": 1, "timer-next-run": 2,
                              "timer-repeat?": 3, "timer-idle?": 4, "timer-id": 5}[name]]
            args = [timer]
        else:
            raise ValueError(f"no fixture for {name}")
        cases.append((args, expected))
    return cases


def literal(value):
    if isinstance(value, bool):
        return "True" if value else "False"
    if isinstance(value, int):
        return str(value)
    if isinstance(value, list):
        return "(list " + " ".join(literal(v) for v in value) + ")" if value else "'()"
    raise ValueError("unsupported fixture value")


def workload_source(target, plan, cases, iterations):
    checks = []
    for args, expected in cases:
        checks.append(f"(when (equal? ({target.name} {' '.join(literal(a) for a in args)}) {literal(expected)}) (set! checks (+ checks 1)))")
    # --eval compiles one expression against the already loaded image.  Local
    # bindings are therefore used for the harness state; injecting top-level
    # defines would ask the compiled image for host bindings that do not exist.
    body = " ".join(checks)
    return (f'(let ([left {iterations}] [checks 0] [start (monotonic-time)]) '
            f'(while (> left 0) {body} (set! left (- left 1))) '
            '(display "__GLEMAX_BENCH__ ") '
            '(display (- (monotonic-time) start)) '
            '(display " ") (display checks) (display " ") '
            f'(display {iterations * len(cases)}) (newline))')


def parse_sample(output, checks):
    lines = [line.split() for line in output.splitlines() if line.startswith("__GLEMAX_BENCH__")]
    if len(lines) != 1 or len(lines[0]) != 4:
        raise ValueError("missing, duplicate or malformed benchmark result")
    _, elapsed, actual, count = lines[0]
    elapsed = float(elapsed)
    if not math.isfinite(elapsed) or elapsed <= 0 or int(actual) != checks or int(count) != checks:
        raise ValueError("invalid time, incomplete work or fixture mismatch")
    return {"elapsed_ns": elapsed * 1e9, "checks": int(actual), "operations": checks}


def positive(value):
    n = int(value)
    if n <= 0:
        raise argparse.ArgumentTypeError("must be positive")
    return n


def main(argv=None):
    parser = argparse.ArgumentParser(description=__doc__)
    add_options(parser)
    parser.add_argument("--inventory-only", action="store_true")
    parser.add_argument("--seed", type=int, default=20261002)
    parser.add_argument("--corpus", type=positive, default=8)
    parser.add_argument("--iterations", type=positive, default=100)
    parser.add_argument("--repeat", type=positive, default=3)
    parser.add_argument("--warmup", type=int, default=1)
    parser.add_argument("--timeout", type=positive, default=30)
    parser.add_argument("--json", type=Path, default=ROOT / "build/bench/functions.json")
    parser.add_argument("--function", action="append", default=[], help="restrict execution by function name")
    args = parser.parse_args(argv)
    if args.warmup < 0:
        parser.error("warmup must be nonnegative")
    ui = MatrixUI(color=args.color, glyphs=args.glyphs)
    try:
        definitions, files = discover(ROOT)
    except (OSError, ValueError) as exc:
        parser.exit(1, f"inventory failed: {exc}\n")
    named = [d for d in definitions if d.kind in ("function", "syntax", "generated", "alias")]
    targets = [d for d in definitions if (d.path, d.name) in FIXTURES and
               (not args.function or d.name in args.function)]
    if set(args.function) - {d.name for d in targets}:
        parser.error("requested function has no safe fixture (see the inventory report)")
    if not targets:
        parser.exit(1, "no safe fixtures discovered; refusing an empty benchmark\n")
    executable = os.environ.get("GLEMAX_BIN", str(ROOT / "glemax"))
    report = {"schema": 1, "created_unix": time.time(), "seed": args.seed,
              "files": files, "definitions": len(definitions), "named_candidates": len(named),
              "corpus": args.corpus, "iterations": args.iterations, "repeat": args.repeat,
              "warmup": args.warmup, "executable": executable, "inventory_only": args.inventory_only,
              "method": "Monad-only seeded safe fixtures; dependencies/setup outside timing; equality checks and live-image loop inside timing",
              "source_hashes": {}, "parser_errors": DISCOVERY_ERRORS[:], "inventory": []}
    if not args.inventory_only:
        try:
            report["binary_sha256"] = hashlib.sha256(Path(executable).read_bytes()).hexdigest()
        except OSError as exc:
            parser.exit(1, f"cannot read benchmark executable: {exc}\n")
    for path in sorted({d.path for d in definitions}):
        report["source_hashes"][path] = hashlib.sha256((ROOT / path).read_bytes()).hexdigest()
    ui.write(ui.paint("Glemax · Monad function census" if not ui.ascii else "Glemax | Monad function census", "bold"))
    ui.write(f"{files} .mon files | {len(definitions)} definitions | {len(named)} named function/syntax/alias candidates")
    if DISCOVERY_ERRORS:
        ui.write(ui.paint(f"{len(DISCOVERY_ERRORS)} file(s) had structural parse errors; retained in the JSON report", "yellow"))
    ui.write(f"{len(targets)} safe fixtures | seed {args.seed} | {args.corpus} inputs each | {args.repeat} measured samples")
    ui.write("Monad only: arbitrary functions and Guile/Emacs equivalents are not inferred or executed.")
    ui.write()
    ui.write(f"{'Function':<24} {'Check':<7} {'Median/check':>14} {'CV':>7} {'Deps':>5}  Location")
    failed, checked, skipped = False, 0, 0
    for d in definitions:
        record = {"id": d.key, "name": d.name, "path": d.path, "line": d.line, "kind": d.kind,
                  "references": d.references, "status": "skipped", "samples_ns": [], "errors": []}
        if d not in targets or args.inventory_only:
            record["reason"] = "inventory-only" if args.inventory_only else "filtered" if (d.path, d.name) in FIXTURES else "no safe fixture; inputs/effects/environment need a contract"
            skipped += 1
        else:
            plan = dependency_plan(d, definitions)
            record["dependencies"] = [n.key for n in plan.definitions[:-1]]
            record["external"] = plan.external
            record["plan_issues"] = plan.issues
            record["status"] = "ok"
            if plan.issues:
                record["status"] = "failed"
                record["errors"] = plan.issues
            else:
                cases = fixture_cases(d.name, args.seed, args.corpus)
                record["inputs_and_expected"] = cases
                source = workload_source(d, plan, cases, args.iterations)
                cmd = [executable, "--batch", "--eval", source]
                record["source_sha256"] = hashlib.sha256(source.encode()).hexdigest()
                for round_number in range(args.warmup + args.repeat):
                    try:
                        proc = subprocess.run(cmd, capture_output=True, text=True, cwd=ROOT,
                                              timeout=args.timeout, stdin=subprocess.DEVNULL,
                                              env={**os.environ, "LC_ALL": "C.UTF-8"})
                        if proc.returncode:
                            raise ValueError(f"exit {proc.returncode}: {proc.stderr[-2000:]}")
                        sample = parse_sample(proc.stdout, args.iterations * args.corpus)
                        if round_number >= args.warmup:
                            record["samples_ns"].append(sample["elapsed_ns"])
                    except (OSError, ValueError, subprocess.TimeoutExpired) as exc:
                        record["status"] = "failed"
                        record["errors"].append(str(exc))
                        break
            if record["status"] == "ok":
                samples = record["samples_ns"]
                if len(samples) != args.repeat:
                    record["status"] = "failed"
                    record["errors"].append("incomplete measured sample set")
                else:
                    operations = args.iterations * args.corpus
                    record["operations_per_sample"] = operations
                    record["median_ns_per_check"] = statistics.median(samples) / operations
                    record["min_ns_per_check"] = min(samples) / operations
                    record["max_ns_per_check"] = max(samples) / operations
                    record["cv_percent"] = statistics.stdev(samples) / statistics.median(samples) * 100 if len(samples) > 1 else 0
                    checked += 1
            failed |= record["status"] == "failed"
            duration = ui.duration(record["median_ns_per_check"]) if record["status"] == "ok" else "failed"
            cv = f"{record['cv_percent']:.1f}%" if record["status"] == "ok" else "n/a"
            ui.write(f"{d.name:<24} [{ui.status(record['status'])}]     {duration:>14} {cv:>7} {len(plan.definitions) - 1:5}  {d.path}:{d.line}")
            for error in record["errors"]:
                safe = "".join(c if c.isprintable() or c == "\n" else "?" for c in error)
                ui.write(ui.paint("  " + safe, "red"))
        report["inventory"].append(record)
    report["summary"] = {"checked": checked, "failed": sum(r["status"] == "failed" for r in report["inventory"]), "skipped": skipped}
    args.json.parent.mkdir(parents=True, exist_ok=True)
    args.json.write_text(json.dumps(report, indent=2) + "\n")
    ui.write()
    ui.write(f"{checked} checked | {report['summary']['failed']} failed | {skipped} inventoried, not executed")
    ui.write("Timing includes result validation and live-image loop overhead; this is not isolated native-call latency.")
    ui.write(ui.paint(f"Full inventory, dependency plans, fixture inputs and raw samples: {args.json}", "cyan"))
    return int(failed)


if __name__ == "__main__":
    raise SystemExit(main())
