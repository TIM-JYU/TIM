"""
Tests that the newest answer (and velp version) is chosen by its time, not by its id.

An imported answer keeps its original time but gets a new id, so an older answer can have a larger id.
"""

import json
from datetime import datetime, timezone

from timApp.admin.answer_cli import delete_old_answers
from timApp.answer.answer import Answer
from timApp.answer.answers import (
    AgeOptions,
    AllAnswersOptions,
    AnswerPrintOptions,
    ValidityOptions,
    get_all_answers,
    get_existing_answers_info,
    get_latest_answers_query,
    get_users_for_tasks,
)
from timApp.document.docinfo import DocInfo
from timApp.plugin.taskid import TaskId
from timApp.tests.server.timroutetest import TimRouteTest
from timApp.timdb.sqa import db, run_sql
from timApp.util.get_fields import get_fields_and_users, RequestedGroups
from timApp.document.viewcontext import default_view_ctx
from timApp.velp.velp_models import Velp, VelpVersion
from timApp.velp.velps import (
    create_new_velp,
    create_velp_content,
    create_velp_version,
    get_latest_velp_version,
)

OLD_TIME = datetime(2020, 1, 1, 12, tzinfo=timezone.utc)
NEW_TIME = datetime(2021, 1, 1, 12, tzinfo=timezone.utc)


class AnswerOrderTest(TimRouteTest):
    """The newest answer is the one with the latest time, whatever the ids are."""

    def add_newer_then_older(self, d: DocInfo) -> tuple[Answer, Answer]:
        """
        Adds an answer of test user 1 to task t, and after it an older answer, as /importAnswers does.
        The older answer gets the larger id.

        :param d: The document of the task.
        :return: The newer and the older answer.
        """
        newer = self.add_answer(
            d, "t", "newer", points=2, user=self.test_user_1, answered_on=NEW_TIME
        )
        db.session.flush()
        older = self.add_answer(
            d, "t", "older", points=1, user=self.test_user_1, answered_on=OLD_TIME
        )
        db.session.commit()
        self.assertGreater(older.id, newer.id)
        return newer, older

    def test_latest_answer_by_time(self):
        """The latest-answer queries choose the newer answer, not the larger id."""
        self.login_test1()
        d = self.try_create_doc()
        newer, older = self.add_newer_then_older(d)
        tid = TaskId(doc_id=d.id, task_name="t")

        info = get_existing_answers_info([self.test_user_1], tid, only_valid=False)
        self.assertEqual(newer, info.latest_answer)
        self.assertEqual(2, info.count)

        latest = (
            run_sql(get_latest_answers_query(tid, [self.test_user_1], False))
            .scalars()
            .all()
        )
        self.assertEqual([newer.id], [a.id for a in latest])

        answers = self.test_user_1.get_answers_for_task(tid.doc_task).all()
        self.assertEqual([newer.id, older.id], [a.id for a in answers])

    def test_answer_number_by_time(self):
        """The ordinal number of an answer counts the answers by time."""
        self.login_test1()
        d = self.try_create_doc()
        newer, older = self.add_newer_then_older(d)
        self.assertEqual(1, older.get_answer_number())
        self.assertEqual(2, newer.get_answer_number())

    def test_points_by_time(self):
        """The points of the newer answer count in the point tally."""
        self.login_test1()
        d = self.try_create_doc()
        self.add_newer_then_older(d)
        tid = TaskId(doc_id=d.id, task_name="t")
        entries = get_users_for_tasks([tid], [self.test_user_1.id])
        self.assertEqual(1, len(entries))
        self.assertEqual(2, entries[0]["task_points"])

    def test_fields_by_time(self):
        """Field queries (for example in tableForm and jsrunner) give the newer answer."""
        self.login_test1()
        d = self.try_create_doc()
        self.add_newer_then_older(d)
        rows, _, _, _ = get_fields_and_users(
            ["t"],
            RequestedGroups(groups=[self.test_user_1.get_personal_group()]),
            d,
            self.test_user_1,
            default_view_ctx,
        )
        self.assertEqual(1, len(rows))
        self.assertEqual({f"{d.id}.t": "newer"}, rows[0]["fields"])

    def test_all_answers_age_by_time(self):
        """The oldest and newest answers in the answer export are chosen by time."""
        self.login_test1()
        d = self.try_create_doc()
        self.add_newer_then_older(d)
        tid = TaskId(doc_id=d.id, task_name="t")
        for age, expected in ((AgeOptions.MIN, "older"), (AgeOptions.MAX, "newer")):
            result = get_all_answers(
                [tid],
                AllAnswersOptions(
                    period_from=datetime(2000, 1, 1, tzinfo=timezone.utc),
                    period_to=datetime(2100, 1, 1, tzinfo=timezone.utc),
                    age=age,
                    valid=ValidityOptions.ALL,
                    print=AnswerPrintOptions.ANSWERS_NO_LINE,
                ),
            )
            self.assertEqual([json.dumps({"c": expected})], result, age)

    def test_delete_old_answers_keeps_newest_by_time(self):
        """The command that deletes old answers keeps the newer answer."""
        self.login_test1()
        d = self.try_create_doc()
        newer, _ = self.add_newer_then_older(d)
        result = delete_old_answers(d, ["t"])
        self.assertEqual(1, result.deleted)
        remaining = self.test_user_1.answers.filter_by(task_id=f"{d.id}.t").all()
        self.assertEqual([newer.id], [a.id for a in remaining])

    def test_import_older_answer(self):
        """An imported older answer does not become the newest, and the import accepts ids out of time order."""
        self.login_test1()
        d = self.try_create_doc()
        newer = self.add_answer(
            d, "t", "newer", points=2, user=self.test_user_1, answered_on=NEW_TIME
        )
        db.session.commit()
        newer_id = newer.id
        self.make_admin(self.test_user_1)
        exported = [
            {
                "content": json.dumps({"c": c}),
                "points": 1,
                "task": "t",
                "time": t.isoformat(),
                "valid": True,
                "doc": d.path,
                "email": self.test_user_1.email,
            }
            # Later in the batch but older: the ids are not in time order.
            for c, t in (
                ("older2", datetime(2020, 6, 1, tzinfo=timezone.utc)),
                ("older1", OLD_TIME),
            )
        ]
        self.json_post(
            "/importAnswers",
            {"exported_answers": exported},
            expect_content={
                "imported": 2,
                "skipped_duplicates": 0,
                "missing_users": [],
            },
        )
        tid = TaskId(doc_id=d.id, task_name="t")
        info = get_existing_answers_info([self.test_user_1], tid, only_valid=False)
        latest = info.latest_answer
        assert latest is not None
        self.assertEqual(newer_id, latest.id)
        numbers = {
            json.loads(a.content)["c"]: a.get_answer_number()
            for a in self.test_user_1.get_answers_for_task(tid.doc_task)
        }
        self.assertEqual({"older1": 1, "older2": 2, "newer": 3}, numbers)


class VelpVersionOrderTest(TimRouteTest):
    """The newest velp version is the one with the latest modification time."""

    def test_latest_velp_version_by_time(self):
        """A velp version with a larger id but an older time is not the newest."""
        self.login_test1()
        velp, newer = create_new_velp(self.test_user_1.id, "newer")
        newer.modify_time = NEW_TIME
        older = create_velp_version(velp)
        create_velp_content(older, "FI", "older", None)
        older.modify_time = OLD_TIME
        db.session.commit()
        self.assertGreater(older.id, newer.id)
        velp_id = velp.id

        content = get_latest_velp_version(velp_id)
        assert content is not None
        self.assertEqual("newer", content.content)
        db.session.expire_all()
        v: Velp = db.session.get(Velp, velp_id)
        versions: list[VelpVersion] = v.velp_versions
        self.assertEqual(["newer", "older"], [vv.content[0].content for vv in versions])
