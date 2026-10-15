import importlib.util
from pathlib import Path
import tempfile
import unittest


RUNNER_PATH = Path(__file__).with_name("run.py")
SPEC = importlib.util.spec_from_file_location("glemax_render_runner", RUNNER_PATH)
runner = importlib.util.module_from_spec(SPEC)
SPEC.loader.exec_module(runner)


class RenderRunnerTests(unittest.TestCase):
    def test_gui_workspace_initializes_visible_scratch_with_scenario(self):
        source_root = RUNNER_PATH.parents[2]
        scenario = RUNNER_PATH.parent / "scenarios" / "plain.mon"
        with tempfile.TemporaryDirectory(prefix="glemax-render-runner-test.") as tmp:
            workspace = Path(tmp)
            home = runner.prepare_workspace(workspace, source_root, scenario)
            init_source = (workspace / "init.mon").read_text()
            self.assertTrue(home.is_dir())
            self.assertTrue((workspace / "lisp").is_symlink())
            self.assertTrue(init_source.startswith('(switch-to-buffer "*scratch*")'))
            self.assertIn("render-bench-", init_source)
            self.assertIn("(buffer-size-current)", init_source)
            self.assertIn("__GLEMAX_RENDER_SCENARIO_READY__", init_source)

    def test_aggregate_keeps_engine_and_window_scopes(self):
        samples = [
            {"frames": 10, "samples": 10,
             "frame_ns": {"p50": 100, "p95": 200, "p99": 300, "max": 400},
             "throughput_fps_p50": 10_000,
             "scopes": {"draw_buffer": {"self_ns": 20, "calls": 10},
                        "beginFrame": {"self_ns": 300, "calls": 10},
                        "endFrame": {"self_ns": 500, "calls": 10},
                        "preload_themes": {"self_ns": 1000, "calls": 1}},
             "engine_frame": {"frames": 10,
                              "timing_ns_per_frame": {"acquire_image": 40},
                              "vertex2d_data_bytes_per_frame": 4096,
                              "vertex2d_count_per_frame": 24}},
            {"frames": 20, "samples": 20,
             "frame_ns": {"p50": 200, "p95": 300, "p99": 400, "max": 500},
             "throughput_fps_p50": 5_000,
             "scopes": {"draw_buffer": {"self_ns": 80, "calls": 20},
                        "beginFrame": {"self_ns": 600, "calls": 20},
                        "endFrame": {"self_ns": 1_000, "calls": 20},
                        "preload_themes": {"self_ns": 2000, "calls": 1}},
             "engine_frame": {"frames": 20,
                              "timing_ns_per_frame": {"acquire_image": 60},
                              "vertex2d_data_bytes_per_frame": 8192,
                              "vertex2d_count_per_frame": 48}},
        ]

        result = runner.aggregate(samples)

        # Median of per-frame self time: (2, 4), (30, 30), and (50, 50) ns.
        self.assertEqual(result["scope_ns_per_frame"]["draw_buffer"], 3)
        self.assertEqual(result["scope_ns_per_frame"]["beginFrame"], 30)
        self.assertEqual(result["scope_ns_per_frame"]["endFrame"], 50)
        self.assertNotIn("preload_themes", result["scope_ns_per_frame"])
        self.assertEqual(result["scope_ns_per_call"]["preload_themes"], 1500)
        self.assertEqual(result["phase_ns_per_frame"]["draw_buffer"], 3)
        self.assertEqual(result["engine_ns_per_frame"]["acquire_image"], 50)
        self.assertEqual(result["engine_counts_per_frame"]["vertex2d_data_bytes_per_frame"], 6144)


if __name__ == "__main__":
    unittest.main()
