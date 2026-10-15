#!/usr/bin/env python3
"""Compare Monad Lisp modules with same-named GNU Emacs Lisp sources."""

from __future__ import annotations

import argparse
import gzip
import os
import re
import sys
from collections import Counter
from dataclasses import dataclass
from pathlib import Path

REPO_ROOT = Path(__file__).resolve().parents[1]
DEFAULT_EMACS_ROOT = Path("/usr/local/share/emacs/32.0.50/lisp/emacs-lisp")
TOKEN_RE = re.compile(r"[A-Za-z_][A-Za-z0-9_?!+*/<>=:-]*|[0-9]+")
FUNCTION_RE = re.compile(
    r"\(\s*(?:define|defun|defmacro|define-syntax)\s+"
    r"(?:\(\s*([A-Za-z_*+!<>=/?-][A-Za-z0-9_*+!<>=/?-]*)|"
    r"([A-Za-z_*+!<>=/?-][A-Za-z0-9_*+!<>=/?-]*))"
)
IGNORED_TOKENS = {
    "begin", "define", "define-syntax", "defmacro", "defun", "lambda",
    "let", "let*", "letrec", "quote", "syntax", "syntax-lambda",
}
ANSI = {"high": "\x1b[1;32m", "related": "\x1b[1;36m", "low": "\x1b[1;33m",
        "missing": "\x1b[1;31m", "error": "\x1b[1;35m", "muted": "\x1b[2m",
        "reset": "\x1b[0m"}


@dataclass(frozen=True)
class Comparison:
    source: Path
    reference: Path | None
    score: float | None
    shared_functions: int
    source_functions: int
    reference_functions: int
    error: str | None = None


def read_source(path: Path) -> str:
    if path.suffix == ".gz":
        with gzip.open(path, "rt", encoding="utf-8", errors="replace") as stream:
            return stream.read()
    return path.read_text(encoding="utf-8", errors="replace")


def strip_comments_and_strings(source: str) -> str:
    """Keep code tokens while excluding comments and string prose."""
    output: list[str] = []
    index = 0
    in_string = False
    in_comment = False
    escaped = False
    while index < len(source):
        char = source[index]
        if in_comment:
            if char == "\n":
                output.append("\n")
                in_comment = False
            else:
                output.append(" ")
        elif in_string:
            output.append(" ")
            if escaped:
                escaped = False
            elif char == "\\":
                escaped = True
            elif char == '"':
                in_string = False
        elif char == ";":
            in_comment = True
            output.append(" ")
        elif char == '"':
            in_string = True
            output.append(" ")
        else:
            output.append(char)
        index += 1
    return "".join(output)


def code_tokens(source: str) -> Counter[str]:
    tokens = [token.lower() for token in TOKEN_RE.findall(strip_comments_and_strings(source))]
    return Counter(token for token in tokens if token not in IGNORED_TOKENS)


def function_names(source: str) -> set[str]:
    code = strip_comments_and_strings(source)
    return {first or second for first, second in FUNCTION_RE.findall(code)}


def _jaccard(left: set[str], right: set[str]) -> float:
    union = left | right
    return len(left & right) / len(union) if union else 1.0


def similarity(left: str, right: str) -> float:
    """Return a 0..100 blended symbol/function-name similarity score."""
    left_tokens = set(code_tokens(left))
    right_tokens = set(code_tokens(right))
    token_score = _jaccard(left_tokens, right_tokens)
    left_functions = function_names(left)
    right_functions = function_names(right)
    if left_functions or right_functions:
        function_score = _jaccard(left_functions, right_functions)
        return 100.0 * (0.55 * token_score + 0.45 * function_score)
    return 100.0 * token_score


def matching_reference(source: Path, emacs_root: Path) -> Path | None:
    """Match the module basename against either installed Elisp source form."""
    stem = source.name[:-4] if source.name.endswith(".mon") else source.stem
    candidates = (emacs_root / f"{stem}.el", emacs_root / f"{stem}.el.gz")
    return next((path for path in candidates if path.is_file()), None)


def compare(source: Path, emacs_root: Path) -> Comparison:
    try:
        source_text = read_source(source)
    except OSError as error:
        return Comparison(source, None, None, 0, 0, 0, str(error))
    reference = matching_reference(source, emacs_root)
    if reference is None:
        return Comparison(source, None, None, 0, len(function_names(source_text)), 0)
    try:
        reference_text = read_source(reference)
    except OSError as error:
        return Comparison(source, reference, None, 0, 0, 0, str(error))
    source_functions = function_names(source_text)
    reference_functions = function_names(reference_text)
    return Comparison(
        source, reference, similarity(source_text, reference_text),
        len(source_functions & reference_functions), len(source_functions), len(reference_functions),
    )


def level(result: Comparison) -> str:
    if result.error:
        return "error"
    if result.reference is None:
        return "missing"
    assert result.score is not None
    if result.score >= 70:
        return "high"
    if result.score >= 35:
        return "related"
    return "low"


def format_diagnostic(result: Comparison, root: Path, *, color: bool = False) -> str:
    kind = level(result)
    label = {"high": "MATCH", "related": "RELATED", "low": "DIVERGED",
             "missing": "NO-PEER", "error": "READ-ERROR"}[kind]
    score = f"{result.score:5.1f}%" if result.score is not None else "   n/a"
    source = result.source.relative_to(root) if result.source.is_relative_to(root) else result.source
    if result.error:
        detail = result.error
    elif result.reference is None:
        detail = "no same-named .el or .el.gz in the Emacs Lisp reference directory"
    else:
        detail = (f"{result.reference.name} · shared functions "
                  f"{result.shared_functions}/{max(result.source_functions, result.reference_functions)}")
    line = f"[{label:9} {score}] {source}  →  {detail}"
    return f"{ANSI[kind]}{line}{ANSI['reset']}" if color else line


def parse_args(argv: list[str] | None = None) -> argparse.Namespace:
    parser = argparse.ArgumentParser(
        description="Recursively compare Monad Lisp modules with same-named Emacs Lisp sources."
    )
    parser.add_argument("--root", type=Path, default=REPO_ROOT / "lisp",
                        help="Monad Lisp root (default: repository lisp/)")
    parser.add_argument("--emacs-root", type=Path, default=DEFAULT_EMACS_ROOT,
                        help="GNU Emacs emacs-lisp source directory")
    parser.add_argument("--name", help="only inspect paths containing this substring")
    parser.add_argument("--fail-under", type=float, metavar="PERCENT",
                        help="exit nonzero for missing references or lower similarity")
    parser.add_argument("--color", choices=("auto", "always", "never"), default="auto",
                        help="ANSI colors (default: auto; use always to force them)")
    return parser.parse_args(argv)


def main(argv: list[str] | None = None) -> int:
    args = parse_args(argv)
    root = args.root.resolve()
    emacs_root = args.emacs_root.resolve()
    if not root.is_dir():
        print(f"[FATAL    ] Monad Lisp root not found: {root}", file=sys.stderr)
        return 2
    if not emacs_root.is_dir():
        print(f"[FATAL    ] Emacs Lisp reference directory not found: {emacs_root}", file=sys.stderr)
        return 2
    sources = sorted(path for path in root.rglob("*.mon") if path.is_file())
    if args.name:
        sources = [path for path in sources if args.name in path.as_posix()]
    if not sources:
        print(f"[FATAL    ] no Monad .mon modules found under {root}", file=sys.stderr)
        return 2
    color = args.color == "always" or (args.color == "auto" and sys.stdout.isatty() and "NO_COLOR" not in os.environ)
    results = [compare(path, emacs_root) for path in sources]
    for result in results:
        print(format_diagnostic(result, root, color=color))
    counts = Counter(level(result) for result in results)
    summary = (f"SUMMARY  {len(results)} modules · {counts['high']} close · "
               f"{counts['related']} related · {counts['low']} diverged · "
               f"{counts['missing']} without peer · {counts['error']} read errors")
    print(f"{ANSI['muted']}{summary}{ANSI['reset']}" if color else summary)
    if any(result.error for result in results):
        return 2
    if args.fail_under is not None and any(
        result.score is None or result.score < args.fail_under for result in results
    ):
        return 1
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
