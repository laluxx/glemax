#!/usr/bin/env python3
"""Generate the G0 C command, primitive, and callback registration census."""

from __future__ import annotations

import csv
import re
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
OUT = ROOT / "docs/migration/g0-registrations.tsv"


def mask_comments_and_macros(text: str) -> str:
    """Hide comments and preprocessor definitions without shifting line numbers."""
    chars = list(text)
    i = 0
    state = "code"
    while i < len(text):
        if state == "code":
            if text.startswith("//", i):
                state = "line-comment"
                chars[i] = chars[i + 1] = " "
                i += 2
                continue
            if text.startswith("/*", i):
                state = "block-comment"
                chars[i] = chars[i + 1] = " "
                i += 2
                continue
            if text[i] == '"':
                state = "string"
        elif state == "line-comment":
            if text[i] == "\n":
                state = "code"
            else:
                chars[i] = " "
        elif state == "block-comment":
            if text.startswith("*/", i):
                chars[i] = chars[i + 1] = " "
                i += 2
                state = "code"
                continue
            if text[i] != "\n":
                chars[i] = " "
        elif state == "string":
            if text[i] == "\\":
                i += 2
                continue
            if text[i] == '"':
                state = "code"
        i += 1

    masked = "".join(chars)
    lines = masked.splitlines(keepends=True)
    in_macro = False
    for index, line in enumerate(lines):
        if not in_macro and re.match(r"\s*#\s*define\b", line):
            in_macro = True
        if in_macro:
            lines[index] = "".join("\n" if char == "\n" else " " for char in line)
            in_macro = line.rstrip("\n").endswith("\\")
    return "".join(lines)


def calls(text: str, pattern: re.Pattern[str]):
    """Yield call name, line, and top-level argument strings."""
    for match in pattern.finditer(text):
        opening = text.find("(", match.start())
        depth = 1
        in_string = False
        escaped = False
        args = []
        start = opening + 1
        i = start
        while i < len(text) and depth:
            char = text[i]
            if in_string:
                if escaped:
                    escaped = False
                elif char == "\\":
                    escaped = True
                elif char == '"':
                    in_string = False
            elif char == '"':
                in_string = True
            elif char == "(":
                depth += 1
            elif char == ")":
                depth -= 1
                if depth == 0:
                    args.append(text[start:i].strip())
                    break
            elif char == "," and depth == 1:
                args.append(text[start:i].strip())
                start = i + 1
            i += 1
        # A C function definition has the opening brace after the closing
        # parenthesis.  Keep invocations, but exclude function declarations
        # and definitions from the registration-site census.
        if depth == 0 and text[i + 1 :].lstrip()[:1] != "{":
            line = text.count("\n", 0, match.start()) + 1
            yield match.group(1), line, args


def first_string(value: str) -> str | None:
    match = re.match(r'^"((?:[^"\\]|\\.)*)"$', value.strip(), re.S)
    return match.group(1) if match else None


def handler_symbol(handler: str) -> str | None:
    """Return a likely C function symbol from a registration expression."""
    match = re.fullmatch(r"\s*\(?\s*([A-Za-z_]\w*)\s*\)?\s*", handler)
    return match.group(1) if match else None


def owns_definition(text: str, symbol: str) -> bool:
    """Find a function definition by requiring a brace after its parameters."""
    macro_symbols = [symbol]
    if symbol.endswith("_native"):
        macro_symbols.append(symbol.removesuffix("_native"))
    if any(
        re.search(r"\bDEFINE_[A-Z0-9_]*\s*\(\s*" + re.escape(macro_symbol) + r"\b", text)
        for macro_symbol in macro_symbols
    ):
        # Command and primitive wrapper functions are often emitted by a
        # source-local DEFINE_* macro rather than spelled out as C bodies.
        return True
    pattern = re.compile(r"\b" + re.escape(symbol) + r"\s*\(")
    for match in pattern.finditer(text):
        opening = text.find("(", match.start())
        depth = 1
        i = opening + 1
        while i < len(text) and depth:
            if text[i] == "(":
                depth += 1
            elif text[i] == ")":
                depth -= 1
            i += 1
        if depth == 0 and text[i:].lstrip().startswith("{"):
            return True
    return False


def main() -> None:
    rows: list[tuple[str, str, str, str, str]] = []
    source_texts: dict[str, str] = {}
    registration = re.compile(
        r"\b(REGISTER_COMMAND[A-Z0-9_]*|REGISTER_NATIVE_COMMAND|"
        r"REGISTER_NATIVE_ACTION|lisp_c_define_gsubr|"
        r"lisp_register_native_command|lisp_register_native_action)\s*\("
    )
    callbacks = re.compile(
        r"\b(register_call_interactively(?:_named)?|"
        r"register_keychord_native_action_guard|"
        r"register_(?:before|after)_keychord_hook|"
        r"register_raw_key_interceptor|register[A-Z][A-Za-z0-9_]*Callback|"
        r"glfwSet[A-Za-z0-9_]*Callback)\s*\("
    )

    for source in sorted((ROOT / "src").rglob("*.c")):
        text = mask_comments_and_macros(source.read_text(errors="replace"))
        relative = source.relative_to(ROOT).as_posix()
        source_texts[relative] = text
        for name, line, args in calls(text, registration):
            exposed = first_string(args[0]) if args else None
            if exposed is None:
                exposed = "<dynamic: " + (args[0] if args else "missing") + ">"
            if name == "lisp_c_define_gsubr":
                family = "Lisp primitive"
                handler = args[4] if len(args) > 4 else "<missing>"
            elif name.startswith("REGISTER_COMMAND"):
                family = "interactive command"
                handler = args[1] if len(args) > 1 else "<missing>"
            elif name == "REGISTER_NATIVE_COMMAND":
                # The macro creates an interactive command and publishes its
                # native dispatcher, so represent both effects at the site.
                handler = args[1] if len(args) > 1 else "<missing>"
                rows.append(("interactive command", exposed, relative, str(line), handler))
                native_handler = handler + "_native" if handler != "<missing>" else handler
                rows.append(("native command publication", exposed, relative, str(line), native_handler))
                continue
            elif name == "REGISTER_NATIVE_ACTION":
                family = "native key action"
                handler = args[1] if len(args) > 1 else "<missing>"
            else:
                family = "native command publication"
                handler = args[1] if len(args) > 1 else "<missing>"
            rows.append((family, exposed, relative, str(line), handler))

        for name, line, args in calls(text, callbacks):
            handler = args[0] if args else "<missing>"
            rows.append(("callback registration", name, relative, str(line), handler))

    owner_cache: dict[tuple[str, str], str] = {}
    OUT.parent.mkdir(parents=True, exist_ok=True)
    with OUT.open("w", newline="") as output:
        writer = csv.writer(output, delimiter="\t", lineterminator="\n")
        writer.writerow(("family", "registered_name", "registration_tu", "line", "handler", "handler_owner_tu"))
        for family, exposed, registration_tu, line, handler in rows:
            symbol = handler_symbol(handler)
            cache_key = (registration_tu, symbol or "")
            owners = owner_cache.get(cache_key)
            if owners is None:
                if symbol and owns_definition(source_texts[registration_tu], symbol):
                    # C registration expressions bind in their own translation
                    # unit. A same-named externally visible helper elsewhere
                    # is not a second owner (for example, lisp_load).
                    owners = [registration_tu]
                else:
                    owners = [
                        path for path, text in source_texts.items()
                        if symbol and owns_definition(text, symbol)
                    ]
                owner_cache[cache_key] = owners
            owner = ",".join(owners) if owners else "<unresolved-or-indirect>"
            writer.writerow((family, exposed, registration_tu, line, handler, owner))
    print(f"wrote {len(rows)} registrations to {OUT.relative_to(ROOT)}")
    for family in sorted({row[0] for row in rows}):
        print(f"{family}: {sum(row[0] == family for row in rows)}")


if __name__ == "__main__":
    main()
