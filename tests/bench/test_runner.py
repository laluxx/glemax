"""A fast or successful subprocess is not proof of a correct benchmark."""
import unittest
import io
import tempfile
from pathlib import Path
import run
import presentation
import functions


class PresentationTests(unittest.TestCase):
    def test_color_policy_and_plain_logs(self):
        self.assertFalse(presentation.color_enabled("auto", False, {}))
        self.assertTrue(presentation.color_enabled("auto", True, {}))
        self.assertFalse(presentation.color_enabled("auto", True, {"NO_COLOR": "1"}))
        self.assertFalse(presentation.color_enabled("auto", True, {"TERM": "dumb"}))
        self.assertTrue(presentation.color_enabled("always", False, {"NO_COLOR": "1"}))
        self.assertFalse(presentation.color_enabled("never", True, {"FORCE_COLOR": "1"}))

    def test_colored_checks_do_not_mean_fast(self):
        output = io.StringIO()
        ui = presentation.MatrixUI(output, color="always")
        ui.header(1, 5, 1)
        ui.row("fixture", {b: {"status": "ok", "median_ns_per_op": n,
                              "stdev_ns_per_op": 0} for b, n in
                             (("monad", 100), ("guile", 50), ("emacs", 200))})
        text = presentation.strip_ansi(output.getvalue())
        self.assertIn("[✓ ✓ ✓]", text)
        self.assertIn("0.50x", text)
        self.assertIn("2.00x", text)
        self.assertIn("median", text)
        self.assertIn("\x1b[", output.getvalue())

    def test_missing_results_are_not_relative_wins(self):
        output = io.StringIO()
        ui = presentation.MatrixUI(output, color="never", glyphs="ascii")
        ui.row("fixture", {b: {"status": s} for b, s in
                           (("monad", "failed"), ("guile", "missing"), ("emacs", "missing"))})
        self.assertIn("[x - -]", output.getvalue())
        self.assertNotIn("\x1b", output.getvalue())
        self.assertNotIn("x faster", output.getvalue())


class FunctionInventoryTests(unittest.TestCase):
    def inventory(self, source):
        return functions.discover_source(source, "fixture.mon")

    def test_structural_discovery_not_comments_strings_or_quoted_data(self):
        definitions = self.inventory('''; (define (fake x) x)
          (define doc "(define (also-fake) 1)")
          '(define (data-only x) x)
          #| (define (block-fake) 1) #| nested |# |#
          (define (real [x : Int] -> Int) "doc" x)
          (define closure (lambda (x) x))
          (define-derived-mode example parent "Example" "doc")''')
        self.assertEqual([d.name for d in definitions], ["doc", "real", "closure", "example"])
        self.assertEqual([d.kind for d in definitions], ["variable", "function", "function", "generated"])

    def test_dependency_closure_pulls_variables_but_not_local_or_quoted_names(self):
        definitions = self.inventory('''(define shared 42)
          (define (helper x) (+ x shared))
          (define (target [x : Int] -> Int)
            (let ([local x]) (helper local)))
          (define (quoted) 'shared)''')
        plan = functions.dependency_plan(definitions[2], definitions)
        self.assertEqual([d.name for d in plan.definitions], ["shared", "helper", "target"])
        self.assertEqual(plan.external, ["+"])
        self.assertEqual(functions.dependency_plan(definitions[3], definitions).external, [])

    def test_ambiguity_and_cycles_are_not_silently_resolved(self):
        definitions = self.inventory('(define (target) (helper))')
        definitions += functions.discover_source('(define (helper) 1)', "a.mon")
        definitions += functions.discover_source('(define (helper) 2)', "b.mon")
        self.assertIn("ambiguous", functions.dependency_plan(definitions[0], definitions).issues[0])
        definitions = self.inventory('(define (a) (b)) (define (b) (a))')
        self.assertIn("cycle", functions.dependency_plan(definitions[0], definitions).issues[0])

    def test_seeded_cases_and_fail_closed_protocol(self):
        self.assertEqual(functions.fixture_cases("max-int", 17, 8),
                         functions.fixture_cases("max-int", 17, 8))
        self.assertNotEqual(functions.fixture_cases("max-int", 17, 8),
                            functions.fixture_cases("max-int", 18, 8))
        self.assertEqual(functions.parse_sample("noise\n__GLEMAX_BENCH__ 0.01 16 16\n", 16)["checks"], 16)
        for output in ("", "__GLEMAX_BENCH__ nan 16 16", "__GLEMAX_BENCH__ 0.1 15 16",
                       "__GLEMAX_BENCH__ 0.1 16 15", "__GLEMAX_BENCH__ 0.1 16 16\n__GLEMAX_BENCH__ 0.1 16 16"):
            with self.assertRaises(ValueError):
                functions.parse_sample(output, 16)

    def test_discovery_includes_tests_and_excludes_generated_trees(self):
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            for path in ("lisp/a.mon", "tests/cases/b.mon", "build/generated.mon"):
                file = root / path
                file.parent.mkdir(parents=True, exist_ok=True)
                file.write_text('(define (found x) x)')
            definitions, files = functions.discover(root)
            self.assertEqual(files, 2)
            self.assertEqual(len(definitions), 2)

    def test_repository_inventory_is_broad_and_reports_parser_edges(self):
        definitions, files = functions.discover(functions.ROOT)
        self.assertGreaterEqual(files, 70)
        self.assertGreaterEqual(len(definitions), 300)
        self.assertTrue(any(d.name == "max-int" for d in definitions))
        self.assertTrue(all(isinstance(error, str) for error in functions.DISCOVERY_ERRORS))


class RunnerTests(unittest.TestCase):
    def test_guile_speed_gate_requires_a_strict_median_win(self):
        self.assertTrue(run.speed_gate_passed(
            {"status": "ok", "median_ns_per_op": 4.9},
            {"status": "ok", "median_ns_per_op": 5.0}))
        self.assertFalse(run.speed_gate_passed(
            {"status": "ok", "median_ns_per_op": 5.0},
            {"status": "ok", "median_ns_per_op": 5.0}))
        self.assertFalse(run.speed_gate_passed(
            {"status": "ok", "median_ns_per_op": 5.1},
            {"status": "ok", "median_ns_per_op": 5.0}))
        self.assertFalse(run.speed_gate_passed(
            {"status": "ok", "median_ns_per_op": 4.0},
            {"status": "missing"}))

    def test_bad_checksum_is_failure(self):
        with self.assertRaisesRegex(ValueError, "checksum"):
            run.validate_sample("call-retained", 10,
                                {"elapsed_ns": 100, "iterations": 10, "checksum": 41})

    def test_missing_or_partial_samples_are_failure(self):
        for sample in ({}, {"elapsed_ns": 1, "checksum": 420},
                       {"elapsed_ns": 1, "checksum": 420, "iterations": 9}):
            with self.assertRaises(ValueError):
                run.validate_sample("call-retained", 10, sample)

    def test_invalid_time_is_failure(self):
        for elapsed in (0, -1, True, "1"):
            with self.assertRaises(ValueError):
                run.validate_sample("cached-read", 10,
                                    {"elapsed_ns": elapsed, "iterations": 10, "checksum": 410})

    def test_checksums_cover_full_work(self):
        self.assertEqual(run.expected_checksum("binding-find", 8192), 8191 * 8192 // 2)
        self.assertEqual(run.expected_checksum("cached-write", 11), 5)
        self.assertEqual(run.expected_checksum("list-walk", 10), 326400)
        self.assertEqual(run.expected_checksum("completion-all", 10), 1000)
        self.assertEqual(run.expected_checksum("completion-try", 10), 90)
        self.assertEqual(run.expected_checksum("language-call", 10), 45)
        self.assertEqual(run.expected_checksum("language-nullary", 10), 410)

    def test_checkmark_requires_all_samples(self):
        self.assertEqual(run.mark({"status": "missing"}), "—")
        self.assertEqual(run.mark({"status": "failed"}), "✗")
        self.assertEqual(run.mark({"status": "ok"}), "✓")


if __name__ == "__main__":
    unittest.main()
