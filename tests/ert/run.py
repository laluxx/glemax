#!/usr/bin/env python3
"""Run Monad-hosted Elisp ERT tests with the repository console UI."""

from __future__ import annotations

import argparse
import os
import re
import shutil
import subprocess
import sys
import tempfile
import time
import tomllib
from concurrent.futures import ThreadPoolExecutor
from dataclasses import dataclass
from pathlib import Path


ROOT = Path(__file__).resolve().parents[2]
ERT_DIR = ROOT / "tests" / "ert"
CATEGORY_FILE = ERT_DIR / "categories.toml"
ERT_MODULE = ROOT / "lisp" / "ert.mon"
ELISP_SUBR = ROOT / "lisp" / "subr.mon"
REQUIRED_METADATA = (
    "TEST-ID",
    "TEST-CONTEXT",
    "TEST-PURPOSE",
    "TEST-ATOM",
    "TEST-EXPECT",
    "TEST-TIER",
    "TEST-CATEGORY",
)
SELECTOR_RE = re.compile(r"^[A-Za-z0-9_./:!?+-]+$")
RESULT_RE = re.compile(r"^(PASS|XFAIL|FAIL) ([^:]+)(?:: (.*))?$")
SUMMARY_RE = re.compile(
    r"^Ran ([0-9]+) tests: ([0-9]+) passed, "
    r"([0-9]+) expected failures, ([0-9]+) failed$"
)
TEST_DECL_RE = re.compile(r"^\s*\(ert-deftest\s+([^\s()]+)", re.MULTILINE)
ANSI_RE = re.compile(r"\x1b\[[0-9;?]*[ -/]*[@-~]")


@dataclass(frozen=True)
class TestFile:
    path: Path
    metadata: dict[str, str]
    test_names: tuple[str, ...]


class Console:
    COLORS = {
        "brand": "1;35",
        "accent": "1;36",
        "success": "1;32",
        "warning": "1;33",
        "error": "1;31",
        "muted": "2",
        "rule": "2;35",
        "strong": "1",
    }
    GLYPHS = {
        "bullet": ("◆", "*"),
        "step": ("›", ">"),
        "ok": ("✓", "OK"),
        "fail": ("✗", "X"),
        "hint": ("↳", "->"),
        "rule": ("─", "-"),
    }

    def __init__(self, no_color: bool, timestamps: str) -> None:
        self.color = (
            not no_color
            and sys.stdout.isatty()
            and "NO_COLOR" not in os.environ
            and os.environ.get("TERM") != "dumb"
        )
        self.timestamps = timestamps
        self.started = time.perf_counter()
        self.width = max(40, min(shutil.get_terminal_size((96, 24)).columns, 120))
        self.unicode = self._supports_unicode()

    @staticmethod
    def _supports_unicode() -> bool:
        encoding = sys.stdout.encoding or "utf-8"
        try:
            "◆✓✗↳─".encode(encoding)
            return True
        except UnicodeEncodeError:
            return False

    def glyph(self, name: str) -> str:
        preferred, fallback = self.GLYPHS[name]
        return preferred if self.unicode else fallback

    def paint(self, style: str, text: str) -> str:
        if not self.color:
            return text
        return f"\033[{self.COLORS[style]}m{text}\033[0m"

    def timestamp(self) -> str:
        if self.timestamps == "off":
            return ""
        if self.timestamps == "elapsed":
            return f"+{time.perf_counter() - self.started:07.3f}"
        now = time.time_ns()
        stamp = time.strftime("%H:%M:%S", time.localtime(now // 1_000_000_000))
        return f"{stamp}.{now // 1_000_000 % 1_000:03d}"

    def prefix(self) -> str:
        stamp = self.timestamp()
        return f"{self.paint('muted', stamp)}  " if stamp else ""

    def header(self, subtitle: str) -> None:
        width = max(1, self.width - len(ANSI_RE.sub("", self.prefix())))
        title = (
            f"{self.paint('brand', self.glyph('bullet'))} "
            f"{self.paint('brand', 'glemax')}  "
            f"{self.paint('muted', '·')}  "
            f"{self.paint('accent', 'ERT Tests')}"
        )
        print(f"{self.prefix()}{title}")
        print(f"{self.prefix()}  {self.paint('muted', subtitle)}")
        print(f"{self.prefix()}{self.paint('rule', self.glyph('rule') * width)}", flush=True)

    def section(self, title: str) -> None:
        prefix = f"{self.prefix()}{self.paint('brand', self.glyph('bullet'))} {self.paint('brand', title)} "
        used = len(ANSI_RE.sub("", prefix))
        print(
            f"{prefix}{self.paint('muted', self.glyph('rule') * max(3, self.width - used))}",
            flush=True,
        )

    def kv(self, key: str, value: str) -> None:
        label = self.paint("strong", key)
        padding = " " * max(1, 22 - len(key))
        print(
            f"  {label}{padding}{self.paint('muted', '·')}  {value}"
        )

    def step(self, text: str) -> None:
        print(f"{self.prefix()}{self.paint('accent', self.glyph('step'))} {text}", flush=True)

    def row(self, label: str, value: str, success: bool | None = None) -> None:
        status = ""
        if success is not None:
            key = "ok" if success else "fail"
            style = "success" if success else "error"
            status = self.paint(style, self.glyph(key))
        padding = " " * max(1, 4 - len(ANSI_RE.sub("", status)))
        print(f"  {status}{padding}{self.paint('muted', label)}  {value}", flush=True)

    def detail(self, text: str, error: bool = False) -> None:
        style = "error" if error else "muted"
        print(
            f"  {self.paint(style, self.glyph('hint'))} {text}",
            file=sys.stderr if error else sys.stdout,
            flush=True,
        )

    def finish(
        self,
        passed: bool,
        elapsed: float,
        counts: tuple[int, int, int] | None,
        summary_kind: str = "tests",
    ) -> None:
        self.section("Summary")
        if counts is not None:
            total, ok, failed = counts
            if summary_kind == "tests":
                self.kv("selected", str(total))
                self.kv("passed", str(ok))
                self.kv("failed", str(failed))
            else:
                self.kv("files", str(total))
                self.kv("result", summary_kind)
        self.kv("elapsed", f"{elapsed:.3f}s")
        mark = "ok" if passed else "fail"
        style = "success" if passed else "error"
        print(
            f"{self.prefix()}{self.paint(style, self.glyph(mark))} "
            f"{'ERT lane green' if passed else 'ERT lane failed'}",
            flush=True,
        )


def parse_metadata(path: Path) -> dict[str, str]:
    metadata: dict[str, str] = {}
    for raw in path.read_text(encoding="utf-8").splitlines():
        line = raw.strip()
        if not line:
            continue
        if line.startswith(";;;"):
            continue
        match = re.fullmatch(r":(TEST-[A-Z-]+) (.+)", line)
        if not match:
            break
        key, value = match.groups()
        if "(" in value or ")" in value:
            raise ValueError(f"{path}: top-level metadata must not be parenthesized: {line}")
        if key in metadata:
            raise ValueError(f"{path}: duplicate {key} metadata")
        metadata[key] = value
    missing = [key for key in REQUIRED_METADATA if not metadata.get(key)]
    if missing:
        raise ValueError(f"{path}: missing top-level metadata: {', '.join(missing)}")
    return metadata


def load_categories() -> dict[str, dict[str, str]]:
    try:
        raw = tomllib.loads(CATEGORY_FILE.read_text(encoding="utf-8"))
    except (OSError, tomllib.TOMLDecodeError) as error:
        raise ValueError(f"{CATEGORY_FILE}: {error}") from error
    categories: dict[str, dict[str, str]] = {}
    for entry in raw.get("category", []):
        category_id = entry.get("id")
        parent = entry.get("parent", "")
        if not isinstance(category_id, str) or not category_id:
            raise ValueError(f"{CATEGORY_FILE}: category requires a nonempty id")
        if category_id in categories:
            raise ValueError(f"{CATEGORY_FILE}: duplicate category id {category_id}")
        if not isinstance(parent, str):
            raise ValueError(f"{CATEGORY_FILE}: invalid parent for {category_id}")
        categories[category_id] = {**entry, "parent": parent}
    for category_id, entry in categories.items():
        seen: set[str] = set()
        current = category_id
        while current:
            if current in seen:
                raise ValueError(f"{CATEGORY_FILE}: category parent cycle at {current}")
            seen.add(current)
            parent = categories.get(current, {}).get("parent", "")
            if parent and parent not in categories:
                raise ValueError(
                    f"{CATEGORY_FILE}: unknown parent {parent} for {current}"
                )
            current = parent
    if not categories:
        raise ValueError(f"{CATEGORY_FILE}: no categories declared")
    return categories


def category_matches(
    file_category: str, selected_category: str, categories: dict[str, dict[str, str]]
) -> bool:
    current = file_category
    while current:
        if current == selected_category:
            return True
        current = categories[current]["parent"]
    return False


def parse_test_names(path: Path) -> tuple[str, ...]:
    names = tuple(TEST_DECL_RE.findall(path.read_text(encoding="utf-8")))
    if not names:
        raise ValueError(f"{path}: no top-level ert-deftest declarations")
    return names


def discover_files(file_selector: str | None) -> list[Path]:
    if file_selector is None:
        files = sorted(ERT_DIR.rglob("*.el"))
    else:
        path = Path(file_selector)
        if not path.is_absolute():
            cwd_path = path.resolve()
            root_path = (ROOT / path).resolve()
            path = cwd_path if cwd_path.is_file() else root_path
        if not path.is_file() or path.suffix != ".el":
            raise ValueError(f"ERT test file not found: {file_selector}")
        files = [path.resolve()]
    if not files:
        raise ValueError(f"no Elisp tests found under {ERT_DIR}")
    return files


def lisp_string(value: str) -> str:
    escaped = value.replace("\\", "\\\\").replace('"', '\\"').replace("\n", "\\n")
    return f'"{escaped}"'


def parse_args(argv: list[str]) -> argparse.Namespace:
    parser = argparse.ArgumentParser(
        description="Run Elisp ERT tests inside the Monad-hosted Glemax image."
    )
    parser.add_argument("selectors", nargs="*", help="optional FILE and exact TEST-NAME")
    parser.add_argument("--name", help="select one exact ERT test symbol")
    parser.add_argument(
        "--category",
        help="run tests in this metadata category and its descendant categories",
    )
    parser.add_argument("--list", action="store_true", help="list selected metadata without running")
    parser.add_argument("--validate-metadata", action="store_true", help="validate the full ERT lane")
    parser.add_argument("--no-color", action="store_true", help="disable ANSI colors")
    parser.add_argument(
        "--timestamps",
        choices=("wall", "elapsed", "off"),
        default=os.environ.get("MONAD_TIMESTAMPS", "wall"),
        help="timestamp format (default: MONAD_TIMESTAMPS or wall)",
    )
    args = parser.parse_args(argv)

    if len(args.selectors) > 2:
        parser.error("use at most FILE TEST-NAME")
    if args.name and args.selectors:
        parser.error("--name cannot be combined with positional selectors")
    args.file = None
    args.test_name = args.name
    if args.selectors:
        first = args.selectors[0]
        if first.endswith(".el"):
            args.file = first
            if len(args.selectors) == 2:
                args.test_name = args.selectors[1]
        else:
            if len(args.selectors) != 1:
                parser.error("a test name without FILE must be the only positional selector")
            args.test_name = first
    if args.test_name and not SELECTOR_RE.fullmatch(args.test_name):
        parser.error(f"invalid exact test selector: {args.test_name}")
    if args.validate_metadata and (args.file or args.test_name or args.list):
        parser.error("--validate-metadata validates the entire lane and takes no selectors")
    return args


def main(argv: list[str] | None = None) -> int:
    args = parse_args(sys.argv[1:] if argv is None else argv)
    console = Console(args.no_color, args.timestamps)
    console.header("Elisp source files run as tests through Monad macros and AST support.")

    try:
        categories = load_categories()
        if args.category and args.category not in categories:
            raise ValueError(f"unknown ERT category: {args.category}")
        paths = discover_files(None if args.validate_metadata else args.file)
        test_files: list[TestFile] = []
        seen: dict[str, Path] = {}
        seen_tests: dict[str, Path] = {}
        for path in paths:
            metadata = parse_metadata(path)
            if metadata["TEST-CATEGORY"] not in categories:
                raise ValueError(
                    f"{path}: unknown TEST-CATEGORY {metadata['TEST-CATEGORY']}"
                )
            test_names = parse_test_names(path)
            test_id = metadata["TEST-ID"]
            if test_id in seen:
                raise ValueError(f"duplicate TEST-ID {test_id}: {seen[test_id]} and {path}")
            seen[test_id] = path
            for test_name in test_names:
                if test_name in seen_tests:
                    raise ValueError(
                        f"duplicate ERT test name {test_name}: "
                        f"{seen_tests[test_name]} and {path}"
                    )
                seen_tests[test_name] = path
            test_files.append(TestFile(path, metadata, test_names))
    except (OSError, ValueError) as error:
        console.section("Validation")
        console.detail(str(error), error=True)
        console.finish(False, time.perf_counter() - console.started, None)
        return 2

    selected_files = [
        test_file
        for test_file in test_files
        if (
            args.validate_metadata
            or not args.category
            or category_matches(
                test_file.metadata["TEST-CATEGORY"], args.category, categories
            )
        )
    ]
    console.section("Selection")
    console.kv("files", str(len(selected_files)))
    console.kv("test", args.test_name or "all")
    console.kv("category", args.category or "all")
    console.kv("mode", "metadata validation" if args.validate_metadata else "list" if args.list else "Monad ERT")
    if args.validate_metadata:
        console.finish(
            True,
            time.perf_counter() - console.started,
            (len(test_files), 0, 0),
            "metadata validated",
        )
        return 0
    if args.list:
        console.section("Registered Elisp Files")
        for test_file in selected_files:
            console.row(
                test_file.metadata["TEST-ID"],
                f"{test_file.metadata['TEST-CATEGORY']}  "
                f"{test_file.path.relative_to(ROOT) if test_file.path.is_relative_to(ROOT) else test_file.path} "
                f"({len(test_file.test_names)} tests)",
            )
        console.finish(
            True,
            time.perf_counter() - console.started,
            (len(selected_files), 0, 0),
            "listed",
        )
        return 0

    test_cases = [
        (test_file, test_name)
        for test_file in selected_files
        for test_name in test_file.test_names
        if args.test_name is None or test_name == args.test_name
    ]
    if not test_cases:
        console.detail(f"ERT test not found: {args.test_name}", error=True)
        console.finish(False, time.perf_counter() - console.started, None)
        return 2

    binary = Path(os.environ.get("GLEMAX_BIN", str(ROOT / "glemax")))
    if not binary.is_absolute():
        binary = (ROOT / binary).resolve()
    if not binary.is_file() or not os.access(binary, os.X_OK):
        console.detail(f"Glemax binary not found or not executable: {binary}", error=True)
        console.finish(False, time.perf_counter() - console.started, None)
        return 2

    console.section("ERT Compatibility")
    console.step(
        f"starting {binary.name} in an isolated image for {len(test_cases)} ERT test(s)"
    )
    start = time.perf_counter()
    passed_count = 0
    failed_count = 0
    runtime_failure = False
    environment = os.environ.copy()
    checkout_core = ROOT.parent / "monadc" / "core"
    if checkout_core.is_dir():
        environment.setdefault("MONAD_CORE", str(checkout_core))
    core_cache = tempfile.TemporaryDirectory(prefix="glemax-ert-core-")
    environment.setdefault("MONAD_CORE_CACHE", core_cache.name)
    def run_case(test_file: TestFile, test_name: str) -> subprocess.CompletedProcess[str]:
        command = [
            str(binary),
            "--batch",
            "--eval",
            f"(load {lisp_string(str(ELISP_SUBR))})",
            "--eval",
            f"(load {lisp_string(str(ERT_MODULE))})",
            "--eval",
            f"(load {lisp_string(str(test_file.path))})",
            "--eval",
            f'(unless (ert-run-tests-batch (quote {test_name})) '
            '(error "ERT tests failed"))',
        ]
        return subprocess.run(
            command,
            cwd=core_cache.name,
            stdin=subprocess.DEVNULL,
            stdout=subprocess.PIPE,
            stderr=subprocess.STDOUT,
            text=True,
            encoding="utf-8",
            errors="replace",
            env=environment,
        )

    # Each test has an editor of its own; results are reported in order.
    jobs = int(os.environ.get("GLEMAX_ERT_JOBS", min(4, os.cpu_count() or 1)))
    pool = ThreadPoolExecutor(max_workers=max(1, jobs))
    started = {
        test_name: pool.submit(run_case, test_file, test_name)
        for test_file, test_name in test_cases
    }
    for test_file, test_name in test_cases:
        saw_pass = False
        child_failure = False
        try:
            process = started[test_name].result()
            for raw in process.stdout.splitlines():
                line = raw.rstrip("\r\n")
                result = RESULT_RE.fullmatch(line)
                summary = SUMMARY_RE.fullmatch(line)
                if result:
                    status, reported_name, detail = result.groups()
                    success = status in {"PASS", "XFAIL"} and reported_name == test_name
                    saw_pass |= success
                    child_failure |= not success
                    console.row(
                        reported_name,
                        "expected failure" if status == "XFAIL" else (
                            "passed" if success else (detail or "failed")
                        ),
                        success,
                    )
                elif summary:
                    total, ok, expected_failures, failed = map(int, summary.groups())
                    child_failure |= (
                        total != 1 or ok + expected_failures != 1 or failed != 0
                    )
                elif line:
                    is_error = bool(
                        re.search(r"\b(error|failed|exception)\b", line, re.IGNORECASE)
                    )
                    runtime_failure |= (
                        "module load failed" in line
                        or "severity: error" in line
                        or bool(re.search(r":\d+:\d+: error:", line))
                        or "callback recursion exceeded" in line
                        or "runtime crash" in line
                    )
                    child_failure |= runtime_failure
                    console.detail(line, error=is_error)
            code = process.returncode
        except OSError as error:
            console.detail(f"could not start Glemax: {error}", error=True)
            code = 127
            child_failure = True
        if code == 0 and saw_pass and not child_failure:
            passed_count += 1
        else:
            failed_count += 1
            if not saw_pass:
                console.row(test_name, "did not report a pass", False)
        runtime_failure |= child_failure or code != 0
    pool.shutdown()
    elapsed = time.perf_counter() - start
    succeeded = failed_count == 0 and not runtime_failure
    console.finish(
        succeeded,
        elapsed,
        (len(test_cases), passed_count, failed_count),
    )
    return 0 if succeeded else 1


if __name__ == "__main__":
    raise SystemExit(main())
