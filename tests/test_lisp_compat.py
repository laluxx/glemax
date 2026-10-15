from __future__ import annotations

import contextlib
import gzip
import io
import sys
import tempfile
import unittest
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parents[1] / "tools"))
import lisp_compat


class LispCompatTests(unittest.TestCase):
    def test_comments_and_docstrings_do_not_inflate_code_similarity(self):
        monad = '(define (paint value) (if value "Monad prose" False)) ; local note\n'
        emacs = '(defun paint (value) (if value "Emacs prose" nil)) ; upstream note\n'
        changed = '(defun erase buffer (when buffer (kill-buffer buffer)))\n'
        self.assertGreater(lisp_compat.similarity(monad, emacs), 65.0)
        self.assertLess(lisp_compat.similarity(monad, changed), 35.0)

    def test_function_name_similarity_counts_different_definitions(self):
        monad = "(define (alpha x) x) (define (beta y) y)"
        emacs = "(defun alpha (x) x) (defun gamma (y) y)"
        result = lisp_compat.similarity(monad, emacs)
        self.assertGreater(result, 30.0)
        self.assertLess(result, 90.0)

    def test_matching_prefers_source_and_falls_back_to_gzip(self):
        with tempfile.TemporaryDirectory() as temporary:
            root = Path(temporary)
            modules = root / "modules"
            references = root / "emacs-lisp"
            modules.mkdir()
            references.mkdir()
            source = modules / "ert.mon"
            source.write_text("(define (ert-run-test test) test)", encoding="utf-8")
            compressed = references / "ert.el.gz"
            with gzip.open(compressed, "wt", encoding="utf-8") as stream:
                stream.write("(defun ert-run-test (test) test)")
            self.assertEqual(lisp_compat.matching_reference(source, references), compressed)
            uncompressed = references / "ert.el"
            uncompressed.write_text("(defun ert-run-test (test) test)", encoding="utf-8")
            self.assertEqual(lisp_compat.matching_reference(source, references), uncompressed)

    def test_diagnostic_levels_distinguish_missing_related_and_close_modules(self):
        with tempfile.TemporaryDirectory() as temporary:
            root = Path(temporary)
            source = root / "module.mon"
            reference = root / "module.el"
            source.write_text("(define (shared value) value)", encoding="utf-8")
            reference.write_text("(defun shared (value) value)", encoding="utf-8")
            high = lisp_compat.compare(source, root)
            self.assertEqual(lisp_compat.level(high), "high")
            self.assertIn("[MATCH", lisp_compat.format_diagnostic(high, root))
            self.assertIn("\x1b[", lisp_compat.format_diagnostic(high, root, color=True))

            reference.write_text("(defun unrelated (buffer) (kill-buffer buffer))", encoding="utf-8")
            low = lisp_compat.compare(source, root)
            self.assertIn(lisp_compat.level(low), {"related", "low"})
            self.assertEqual(lisp_compat.level(lisp_compat.Comparison(source, None, None, 0, 0, 0)), "missing")

    def test_recursive_cli_filters_and_fail_under(self):
        with tempfile.TemporaryDirectory() as temporary:
            base = Path(temporary)
            modules = base / "lisp"
            references = base / "emacs-lisp"
            nested = modules / "subsystem"
            nested.mkdir(parents=True)
            references.mkdir()
            (nested / "api.mon").write_text("(define (api value) value)", encoding="utf-8")
            (references / "api.el").write_text("(defun api (value) value)", encoding="utf-8")
            output = io.StringIO()
            with contextlib.redirect_stdout(output):
                status = lisp_compat.main([
                    "--root", str(modules), "--emacs-root", str(references),
                    "--name", "subsystem/api", "--color", "never", "--fail-under", "70",
                ])
            self.assertEqual(status, 0)
            lines = output.getvalue().splitlines()
            self.assertEqual(len(lines), 2)
            self.assertIn("subsystem/api.mon", lines[0])
            self.assertIn("SUMMARY  1 modules", lines[1])

            (references / "api.el").write_text(
                "(defun erase (buffer) (kill-buffer buffer))", encoding="utf-8"
            )
            with contextlib.redirect_stdout(io.StringIO()):
                status = lisp_compat.main([
                    "--root", str(modules), "--emacs-root", str(references),
                    "--color", "never", "--fail-under", "70",
                ])
            self.assertEqual(status, 1)

            diagnostics = io.StringIO()
            with contextlib.redirect_stdout(io.StringIO()), contextlib.redirect_stderr(diagnostics):
                status = lisp_compat.main([
                    "--root", str(modules), "--emacs-root", str(references),
                    "--name", "does-not-exist", "--color", "never",
                ])
            self.assertEqual(status, 2)
            self.assertIn("no Monad .mon modules", diagnostics.getvalue())


if __name__ == "__main__":
    unittest.main()
