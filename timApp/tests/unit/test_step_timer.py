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
