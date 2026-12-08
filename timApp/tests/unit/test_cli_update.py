import subprocess
import unittest
from unittest.mock import DEFAULT, call, patch

from cli.commands import update
from cli.util.errors import CLIError


class UpdateTest(unittest.TestCase):
    def test_stop_with_only_excluded_services(self):
        with (
            patch.multiple(
                update,
                run_compose=DEFAULT,
                get_compose_cmd=DEFAULT,
                run_cmd=DEFAULT,
            ) as mocks,
        ):
            mocks["run_cmd"].return_value = subprocess.CompletedProcess(
                [], 0, "postgresql\ncaddy\n"
            )
            update._stop_services({"postgresql", "caddy"})
            self.assertEqual(
                mocks["run_compose"].call_args_list, [call(["stop", "tim"])]
            )

    def test_stop_other_services_by_service_name(self):
        with (
            patch.multiple(
                update,
                run_compose=DEFAULT,
                get_compose_cmd=DEFAULT,
                run_cmd=DEFAULT,
            ) as mocks,
        ):
            mocks["run_cmd"].return_value = subprocess.CompletedProcess(
                [], 0, "redis\npostgresql\ncaddy\ncelery\n"
            )
            update._stop_services({"postgresql", "caddy"})
            self.assertEqual(
                mocks["run_compose"].call_args_list,
                [call(["stop", "tim"]), call(["stop", "celery", "redis"])],
            )

    def test_postgresql_start_retries_until_ready(self):
        with (
            patch.multiple(
                update,
                run_compose=DEFAULT,
                get_compose_cmd=DEFAULT,
                run_cmd=DEFAULT,
            ) as mocks,
            patch.object(update.time, "sleep"),
        ):
            mocks["get_compose_cmd"].side_effect = lambda args: args
            mocks["run_cmd"].side_effect = [
                subprocess.CompletedProcess([], 1),
                subprocess.CompletedProcess([], 0),
            ]
            update._start_postgresql()
            mocks["run_compose"].assert_called_once_with(["up", "-d", "postgresql"])
            self.assertEqual(mocks["run_cmd"].call_count, 2)
            self.assertEqual(
                mocks["run_cmd"].call_args.args[0][:4],
                ["exec", "-T", "postgresql", "pg_isready"],
            )

    def test_postgresql_probe_timeout_is_retried(self):
        with (
            patch.multiple(
                update,
                run_compose=DEFAULT,
                get_compose_cmd=DEFAULT,
                run_cmd=DEFAULT,
            ) as mocks,
            patch.object(update.time, "sleep"),
        ):
            mocks["run_cmd"].side_effect = [
                subprocess.TimeoutExpired("pg_isready", 5),
                subprocess.CompletedProcess([], 0),
            ]
            update._start_postgresql()
            self.assertEqual(mocks["run_cmd"].call_count, 2)

    def test_postgresql_timeout_stops_before_migration(self):
        with (
            patch.multiple(
                update,
                _stop_services=DEFAULT,
                run_compose=DEFAULT,
                get_compose_cmd=DEFAULT,
                run_cmd=DEFAULT,
                _migrate_db=DEFAULT,
                up=DEFAULT,
            ) as mocks,
            patch.object(update.time, "monotonic", side_effect=[0, 0, 61, 61]),
        ):
            mocks["run_cmd"].return_value = subprocess.CompletedProcess([], 1)
            with self.assertRaisesRegex(CLIError, "did not become ready"):
                update.db()
            mocks["_migrate_db"].assert_not_called()
            mocks["up"].assert_not_called()

    def test_update_strategies_wait_before_migration(self):
        with (
            patch.multiple(
                update,
                _stop_services=DEFAULT,
                _start_postgresql=DEFAULT,
                _migrate_db=DEFAULT,
                up=DEFAULT,
                run_compose=DEFAULT,
                build_rust=DEFAULT,
                compile_translations=DEFAULT,
                js=DEFAULT,
            ) as mocks,
        ):
            sequence = unittest.mock.Mock()
            sequence.attach_mock(mocks["_start_postgresql"], "database")
            sequence.attach_mock(mocks["_migrate_db"], "migrate")
            update.db()
            update.all()
            self.assertEqual(
                sequence.mock_calls,
                [call.database(), call.migrate(), call.database(), call.migrate()],
            )
