"""Tests for giving users and groups their ids in production (timApp.timdb.give_ids)."""

import json
from pathlib import Path

from sqlalchemy import text

from timApp.document.docentry import DocEntry
from timApp.readmark.readings import mark_read
from timApp.tests.db.timdbtest import TimDbTest
from timApp.timdb.dbaccess import get_files_path
from timApp.timdb.give_ids import IdGiver, describe_given_ids
from timApp.timdb.machine_id import NO_MACHINE_ID, NUMBERS_PER_MACHINE
from timApp.timdb.machine_id_convert import (
    FIND_FOREIGN_KEYS,
    ConversionError,
    KeepGroup,
    KeepUser,
)
from timApp.timdb.sqa import db
from timApp.user.user import User
from timApp.user.usergroup import UserGroup

MACHINE = 200
"""The machine id of this TIM in the tests."""


def make_giver(users: list[str], groups: list[str], machine: int = MACHINE) -> IdGiver:
    """Creates an IdGiver for the test database.

    :param users: The users, as name=user_id:group_id.
    :param groups: The groups, as name=group_id.
    :param machine: The machine id of this TIM.
    :return: The IdGiver.
    """
    return IdGiver(
        db.session.connection(),
        machine,
        get_files_path(),
        [KeepUser.parse(u) for u in users],
        [KeepGroup.parse(g) for g in groups],
    )


def log_groups(log: Path) -> set[int]:
    """Reads the group ids of a changelog.

    :param log: The changelog.
    :return: The ids.
    """
    return {json.loads(line)["group_id"] for line in log.read_text().splitlines()}


def foreign_keys() -> set[tuple[str, str, str]]:
    """Reads the foreign keys of the database.

    :return: The table, name and definition of each.
    """
    rows = db.session.connection().execute(FIND_FOREIGN_KEYS)
    return {(r.table_name, r.name, r.definition) for r in rows}


class GiveIdsTest(TimDbTest):
    """Users and groups get given ids, and everything that refers to them follows."""

    def test_give_ids(self) -> None:
        """A dry run changes nothing; the real run moves the user, the groups
        and their references, and a second run finds nothing to do."""
        group = self.test_user_1.get_personal_group()
        doc = DocEntry.create("give/own", group)
        doc.document.add_paragraph("own text")
        mark_read(group.id, doc.document, doc.document.get_paragraphs()[0])
        db.session.commit()
        user_id, group_id, other_id = self.test_user_1.id, group.id, self.test_user_2.id
        memberships = {g.name for g in self.test_user_1.groups}
        insert = text(
            "INSERT INTO celery_periodic_task (name, task, args, total_run_count) "
            "VALUES (:name, 'x', :args, 0)"
        )
        db.session.execute(
            insert, {"name": "give1", "args": json.dumps([user_id, "5.t", {}])}
        )
        db.session.execute(insert, {"name": "give2", "args": json.dumps([user_id, 7])})
        db.session.commit()
        log = get_files_path() / "docs" / str(doc.id) / "changelog"
        self.assertEqual({group_id}, log_groups(log))
        keys = foreign_keys()
        users, groups = ["testuser1=1000001:1000002"], ["Administrators=803"]

        dry = make_giver(users, groups).run(dry_run=True)
        db.session.commit()
        self.assertIsNotNone(db.session.get(User, user_id))
        self.assertEqual({group_id}, log_groups(log))

        report = make_giver(users, groups).run(dry_run=False)
        db.session.commit()
        db.session.expire_all()
        self.assertEqual(dry, report)
        self.assertEqual(3, len(report.given))
        self.assertEqual(1, report.rows["readparagraph.usergroup_id"])
        self.assertEqual(keys, foreign_keys())
        self.assertIsNone(db.session.get(User, user_id))
        user = self.test_user_1
        self.assertEqual(1000001, user.id)
        self.assertEqual(1000002, user.get_personal_group().id)
        self.assertEqual(memberships, {g.name for g in user.groups})
        self.assertEqual(803, UserGroup.get_admin_group().id)
        self.assertEqual(other_id, self.test_user_2.id)
        found = DocEntry.find_by_path("give/own")
        assert found is not None
        self.assertEqual([1000002], [g.id for g in found.owners])
        self.assertEqual({1000002}, log_groups(log))
        args = db.session.execute(
            text(
                "SELECT args FROM celery_periodic_task "
                "WHERE name LIKE 'give%' ORDER BY name"
            )
        ).scalars()
        self.assertEqual(
            [[1000001, "5.t", {}], [user_id, 7]], [json.loads(a) for a in args]
        )

        again = make_giver(users, groups).run(dry_run=False)
        self.assertEqual(3, len(again.already))
        self.assertIn("Nothing to change.", describe_given_ids(again, False))

    def test_restore_files(self) -> None:
        """If the database changes are not committed, the changelogs get back their content."""
        group = self.test_user_3.get_personal_group()
        doc = DocEntry.create("give/restore", group)
        doc.document.add_paragraph("text")
        db.session.commit()
        log = get_files_path() / "docs" / str(doc.id) / "changelog"
        old = log.read_text()
        giver = make_giver(["testuser3=2000001:2000002"], [])
        giver.run(dry_run=False)
        self.assertEqual({2000002}, log_groups(log))
        db.session.rollback()
        giver.restore_files()
        self.assertEqual(old, log.read_text())

    def test_other_official_machine(self) -> None:
        """An official TIM other than production can give the ids of production."""
        report = make_giver(["testuser3=4000001:4000002"], [], 2).run(dry_run=True)
        self.assertEqual(2, len(report.given))
        db.session.rollback()

    def test_refused(self) -> None:
        """Wrong machines, unknown names and ids that cannot be given stop the change."""
        other = self.test_user_2
        own = MACHINE * NUMBERS_PER_MACHINE + 5
        free = "3000001:3000002"
        for users, groups, machine, message in (
            ([f"testuser3={free}"], [], 0, "production"),
            ([f"testuser3={free}"], [], NO_MACHINE_ID, "convert"),
            ([], [], MACHINE, "at least one"),
            ([f"nobody={free}"], [], MACHINE, "log in"),
            ([], ["nogroup=3000001"], MACHINE, "not found"),
            ([f"testuser3={other.id}:3000002"], [], MACHINE, "testuser2 has it"),
            ([f"testuser3={own}:3000002"], [], MACHINE, "another TIM"),
            (["testuser3=0:3000002"], [], MACHINE, "another TIM"),
            (
                [f"testuser3={free}", "testuser2=3000001:3000003"],
                [],
                MACHINE,
                "given to two",
            ),
            (
                [f"testuser3={free}", "testuser3=3000003:3000004"],
                [],
                MACHINE,
                "given twice",
            ),
            ([], ["Logged-in users=3000001"], MACHINE, "reserved"),
        ):
            with self.subTest(message=message, users=users, groups=groups):
                with self.assertRaisesRegex(ConversionError, message):
                    make_giver(users, groups, machine).run(dry_run=False)
        db.session.rollback()
