"""Tests for StepTimer, which logs the durations of the steps of an operation."""

import unittest
from unittest import mock

from timApp.util import logger


class StepTimerTest(unittest.TestCase):
    def test_steps_and_total_are_logged(self):
        """Each step tells its own time and done the whole time."""
        times = iter([10.0, 12.5, 13.0, 20.25])
        with (
            mock.patch.object(
                logger.time, "monotonic", side_effect=lambda: next(times)
            ),
            mock.patch.object(logger, "log_info") as log,
        ):
            timer = logger.StepTimer("ZIP import into f")
            timer.step("read 3 entries")
            timer.step("imported 2 documents")
            timer.done()
        self.assertEqual(
            [
                mock.call("ZIP import into f: read 3 entries in 2.5 s"),
                mock.call("ZIP import into f: imported 2 documents in 0.5 s"),
                mock.call("ZIP import into f: done in 10.2 s"),
            ],
            log.call_args_list,
        )


class ProfiledTest(unittest.TestCase):
    def test_profile_is_logged_only_when_enabled(self):
        """An enabled profile logs the calls of the block, also if it raises."""

        def slow_step() -> int:
            """Do something to profile.

            :return: A sum.
            """
            return sum(range(1000))

        with mock.patch.object(logger, "log_info") as log:
            with logger.profiled("ZIP import into f", False):
                slow_step()
            self.assertEqual([], log.call_args_list)
            with self.assertRaises(KeyError):
                with logger.profiled("ZIP import into f", True):
                    slow_step()
                    raise KeyError("x")
        [message] = [c.args[0] for c in log.call_args_list]
        self.assertTrue(message.startswith("ZIP import into f: profile\n"))
        self.assertIn("slow_step", message)

    def test_a_running_profiler_is_left_alone(self):
        """Inside another profile the block runs without a profile of its own."""
        outer = logger.cProfile.Profile()
        outer.enable()
        try:
            with mock.patch.object(logger, "log_info") as log:
                with logger.profiled("ZIP export of f", True):
                    pass
        finally:
            outer.disable()
        self.assertEqual([], log.call_args_list)


class ProfiledIfConfiguredTest(unittest.TestCase):
    def test_setting_turns_the_profile_on(self):
        """The decorated function is profiled only when the setting is on."""
        from flask import Flask

        @logger.profiled_if_configured("ZIP import", "PROFILE_IT")
        def work(n: int) -> int:
            """Do something to profile.

            :param n: How much.
            :return: A sum.
            """
            return sum(range(n))

        app = Flask(__name__)
        with mock.patch.object(logger, "log_info") as log:
            with app.app_context():
                self.assertEqual(45, work(10))
                app.config["PROFILE_IT"] = True
                self.assertEqual(45, work(10))
        [message] = [c.args[0] for c in log.call_args_list]
        self.assertTrue(message.startswith("ZIP import: profile\n"))
