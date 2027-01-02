"""Tests for the machine ranges of id sequences (timApp.timdb.machine_id)."""

import unittest
from datetime import timedelta

from sqlalchemy import Connection, select, text

from timApp.answer.answer import Answer, NEWEST_ANSWER_FIRST, newest_answer_id
from timApp.answer.answers import save_answer
from timApp.document.docentry import DocEntry
from timApp.plugin.taskid import TaskId
from timApp.tests.db.timdbtest import TimDbTest
from timApp.timdb.machine_id import (
    GLOBAL_ID_TABLES,
    NO_MACHINE_ID,
    MAX_MACHINE_ID,
    NUMBERS_PER_MACHINE,
    SequenceState,
    TEMP_USER_SEQUENCE_NAME,
    apply_sequence_changes,
    id_range,
    machine_of_limits,
    plan_machine_sequences,
    sequence_problems,
    sequence_states,
    sequence_warnings,
    temp_user_id_range,
)
from timApp.timdb.sqa import db
from timApp.user.user import User, UserInfo
from timApp.user.users import create_anonymous_user

TABLE = "machine_id_test"
"""A scratch table, so that the tests do not move the real sequences."""

TEMP_SEQUENCE = "machine_id_test_temp_seq"
"""A scratch descending sequence for the negative ids."""

K = NUMBERS_PER_MACHINE
"""Shorter name for 10^11."""


class MachineRangeTest(unittest.TestCase):
    """Ranges of machines without the database."""

    def test_ranges(self) -> None:
        """The ranges of machines 0 and 100 and of their temporary users."""
        self.assertEqual((1, K - 1), (id_range(0).first, id_range(0).last))
        self.assertEqual(
            (100 * K, 101 * K - 1), (id_range(100).first, id_range(100).last)
        )
        r = temp_user_id_range(0)
        self.assertEqual((-1, -(K - 1)), (r.first, r.last))
        self.assertTrue(r.descending)
        r = temp_user_id_range(100)
        self.assertEqual((-(100 * K + 1), -(101 * K - 1)), (r.first, r.last))
        self.assertEqual(90070, MAX_MACHINE_ID)
        self.assertLessEqual(id_range(MAX_MACHINE_ID).last, 2**53 - 1)
        self.assertGreater(id_range(MAX_MACHINE_ID).last + K, 2**53 - 1)
        with self.assertRaises(ValueError):
            id_range(MAX_MACHINE_ID + 1)
        with self.assertRaises(ValueError):
            id_range(-1)

    def test_machine_of_limits(self) -> None:
        """Limits are recognised as a machine only when both match it."""
        self.assertEqual(0, machine_of_limits(1, K - 1))
        self.assertEqual(100, machine_of_limits(100 * K, 101 * K - 1))
        self.assertEqual(100, machine_of_limits(-(101 * K - 1), -(100 * K + 1)))
        self.assertEqual(0, machine_of_limits(-(K - 1), -1))
        self.assertIsNone(machine_of_limits(1, 2**63 - 1))
        self.assertIsNone(machine_of_limits(1, 2**31 - 1))
        self.assertIsNone(machine_of_limits(100 * K, 2**63 - 1))

    def test_problems(self) -> None:
        """The startup check compares the limits with TIM_MACHINE_ID."""
        machine0 = SequenceState("t", "t_id_seq", 1, K - 1, 1, 5)
        machine100 = SequenceState("t", "t_id_seq", 100 * K, 101 * K - 1, 1, None)
        unlimited = SequenceState("t", "t_id_seq", 1, 2**63 - 1, 1, 5)
        self.assertEqual([], sequence_problems([machine0, unlimited], NO_MACHINE_ID))
        self.assertEqual(1, len(sequence_problems([machine100], NO_MACHINE_ID)))
        self.assertEqual([], sequence_problems([machine0], 0))
        self.assertEqual([], sequence_problems([machine100], 100))
        self.assertEqual(1, len(sequence_problems([machine0], 100)))
        self.assertEqual(1, len(sequence_problems([unlimited], 0)))

    def test_warnings(self) -> None:
        """A nearly full range gives a warning."""
        nearly_full = SequenceState("t", "t_id_seq", 1, K - 1, 1, int(K * 0.95))
        self.assertEqual(1, len(sequence_warnings([nearly_full])))
        self.assertEqual(
            [], sequence_warnings([SequenceState("t", "t_id_seq", 1, K - 1, 1, 10)])
        )


class MachineSequenceTest(TimDbTest):
    """Planning and setting the sequences, on a scratch table."""

    def setUp(self) -> None:
        """Creates the scratch table and sequence."""
        super().setUp()
        conn = db.session.connection()
        conn.exec_driver_sql(f"DROP TABLE IF EXISTS {TABLE}")
        conn.exec_driver_sql(f"DROP SEQUENCE IF EXISTS {TEMP_SEQUENCE}")
        conn.exec_driver_sql(f"CREATE TABLE {TABLE} (id bigserial PRIMARY KEY)")
        conn.exec_driver_sql(
            f"CREATE SEQUENCE {TEMP_SEQUENCE} INCREMENT BY -1 "
            f"MINVALUE {-(K - 1)} MAXVALUE -1 START WITH -1"
        )
        db.session.commit()

    def tearDown(self) -> None:
        """Drops the scratch table and sequence."""
        db.session.rollback()
        conn = db.session.connection()
        conn.exec_driver_sql(f"DROP TABLE IF EXISTS {TABLE}")
        conn.exec_driver_sql(f"DROP SEQUENCE IF EXISTS {TEMP_SEQUENCE}")
        db.session.commit()
        super().tearDown()

    @staticmethod
    def states(conn: Connection) -> list[SequenceState]:
        """Reads the scratch sequences.

        :param conn: The database connection.
        :return: The state of the scratch id sequence and of the scratch temporary sequence.
        """
        return sequence_states(conn, [TABLE], TABLE, TEMP_SEQUENCE)

    def set_machine(self, machine: int) -> None:
        """Moves the scratch sequences to a machine and commits.

        :param machine: The machine id.
        """
        conn = db.session.connection()
        apply_sequence_changes(
            conn, plan_machine_sequences(conn, machine, self.states(conn))
        )
        db.session.commit()

    @staticmethod
    def next_ids() -> tuple[int, int]:
        """Takes the next value of both scratch sequences.

        :return: The next positive id and the next negative id.
        """
        conn = db.session.connection()
        positive = conn.execute(
            text(f"INSERT INTO {TABLE} DEFAULT VALUES RETURNING id")
        ).scalar_one()
        negative = conn.execute(text(f"SELECT nextval('{TEMP_SEQUENCE}')")).scalar_one()
        db.session.commit()
        return positive, negative

    @staticmethod
    def insert(*ids: int) -> None:
        """Inserts rows with given ids, as a transfer from another machine would.

        :param ids: The ids.
        """
        conn = db.session.connection()
        for i in ids:
            conn.execute(text(f"INSERT INTO {TABLE} (id) VALUES (:id)"), {"id": i})
        db.session.commit()

    def test_states_of_real_tables(self) -> None:
        """All global tables and the temporary users have a sequence."""
        states = sequence_states(db.session.connection())
        tables = {s.table for s in states}
        self.assertEqual(set(GLOBAL_ID_TABLES), tables)
        self.assertIn(
            TEMP_USER_SEQUENCE_NAME, {s.sequence.split(".")[-1] for s in states}
        )

    def test_new_machine_starts_from_its_range(self) -> None:
        """An empty range starts from its first id, also for temporary users."""
        self.insert(1, 2, 3)
        self.set_machine(100)
        self.assertEqual((100 * K, -(100 * K + 1)), self.next_ids())
        self.assertEqual((100 * K + 1, -(100 * K + 2)), self.next_ids())
        conn = db.session.connection()
        self.assertEqual([], sequence_problems(self.states(conn), 100))
        # Both the positive and the negative sequence.
        self.assertEqual(2, len(sequence_problems(self.states(conn), 0)))

    def test_continues_after_used_ids(self) -> None:
        """Rows already in the range are not given again; other machines do not matter."""
        self.insert(100 * K + 7, 200 * K + 50, 5)
        self.set_machine(100)
        self.assertEqual(100 * K + 8, self.next_ids()[0])
        self.set_machine(100)
        self.assertEqual(100 * K + 9, self.next_ids()[0])

    def test_machine_0_never_goes_back(self) -> None:
        """Setting machine 0 on a copy of production keeps the sequence where it is."""
        self.next_ids()
        self.next_ids()
        self.insert(100 * K + 1)
        conn = db.session.connection()
        conn.exec_driver_sql(f"SELECT setval('{TABLE}_id_seq', 1000)")
        db.session.commit()
        self.set_machine(0)
        self.assertEqual((1001, -3), self.next_ids())
        conn = db.session.connection()
        changes = plan_machine_sequences(conn, 0, self.states(conn))
        self.assertFalse(any(c.changes_anything for c in changes))

    def test_full_range_stops(self) -> None:
        """The sequence does not give ids past the end of the range."""
        self.insert(101 * K - 1)
        conn = db.session.connection()
        with self.assertRaises(ValueError):
            plan_machine_sequences(conn, 100, self.states(conn))


class OtherMachineRowsTest(TimDbTest):
    """Rows that come from another machine with their own ids."""

    def test_temp_users_stay_in_own_range(self) -> None:
        """A temporary user of another machine does not move the ids of new ones."""
        first = create_anonymous_user("machinetest", "Machine test")
        db.session.commit()
        User.create_with_group(
            UserInfo(username="othermachinetemp", full_name="Other"),
            uid=-(100 * K + 5),
        )
        db.session.commit()
        second = create_anonymous_user("machinetest", "Machine test")
        db.session.commit()
        self.assertTrue(-K < second.id < first.id < 0)
        self.assertEqual(first.id - 1, second.id)
        self.assertEqual(f"machinetest{-second.id}", second.name)

    def test_older_answer_of_other_machine_is_not_newest(self) -> None:
        """A larger id from another machine does not make an older answer the newest."""
        d = DocEntry.create("machine_id_answers", self.test_user_1.get_personal_group())
        task_id = TaskId.parse(f"{d.id}.t")
        newer = save_answer([self.test_user_1], task_id, "newer", points=None)
        assert newer is not None
        db.session.commit()
        conn = db.session.connection()
        old_last = conn.execute(
            text("SELECT last_value FROM answer_id_seq")
        ).scalar_one()
        # The tests have a machine id, which limits the sequence to its range.
        conn.exec_driver_sql("ALTER SEQUENCE answer_id_seq NO MAXVALUE")
        conn.exec_driver_sql(f"SELECT setval('answer_id_seq', {100 * K + 4})")
        try:
            older = save_answer(
                [self.test_user_1],
                task_id,
                "older",
                points=None,
                answered_on=newer.answered_on - timedelta(days=1),
            )
            assert older is not None
            db.session.commit()
        finally:
            conn = db.session.connection()
            conn.exec_driver_sql(f"SELECT setval('answer_id_seq', {old_last})")
            conn.exec_driver_sql(f"ALTER SEQUENCE answer_id_seq MAXVALUE {K - 1}")
            db.session.commit()
        self.assertEqual(100 * K + 5, older.id)
        self.assertEqual(
            newer.id,
            db.session.scalars(
                select(Answer.id)
                .where(Answer.task_id == task_id.doc_task)
                .order_by(*NEWEST_ANSWER_FIRST)
            ).first(),
        )
        self.assertEqual(
            newer.id,
            db.session.scalar(
                select(newest_answer_id()).where(Answer.task_id == task_id.doc_task)
            ),
        )
