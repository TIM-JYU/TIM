"""Tests that TIM works with ids of a machine other than production (machine 0)."""
from sqlalchemy import select, text

from timApp.answer.answer import Answer
from timApp.auth.accesstype import AccessType
from timApp.note.usernote import UserNote
from timApp.readmark.readparagraph import ReadParagraph
from timApp.tests.server.timroutetest import TimRouteTest
from timApp.timdb.sqa import db, run_sql
from timApp.user.user import User, UserInfo

FIRST_ID = 10**11
"""First id of machine 1. Does not fit in 32 bits."""

GLOBAL_SEQUENCES = [
    "annotation_id_seq",
    "answer_id_seq",
    "block_id_seq",
    "useraccount_id_seq",
    "usergroup_id_seq",
    "velp_id_seq",
    "velplabel_id_seq",
    "velpversion_id_seq",
]


class MachineIdTest(TimRouteTest):
    def setUp(self):
        super().setUp()
        for seq in GLOBAL_SEQUENCES:
            db.session.execute(
                text(
                    f"ALTER SEQUENCE {seq} MINVALUE {FIRST_ID} MAXVALUE {2 * FIRST_ID - 1} "
                    f"START WITH {FIRST_ID} RESTART WITH {FIRST_ID}"
                )
            )
        db.session.commit()

    def test_large_ids(self):
        self.login_test1()
        d = self.create_doc(
            initial_par="""
``` {#t plugin="textfield"}
```
"""
        )
        self.assertGreaterEqual(d.id, FIRST_ID)
        par = d.document.get_paragraphs()[0]

        # Task id, answer and answer browser
        task_id = f"{d.id}.t"
        for value in ("a", "b"):
            self.post_answer("textfield", task_id, user_input={"c": value})
        answers = run_sql(select(Answer).order_by(Answer.id)).scalars().all()
        self.assertEqual([task_id, task_id], [a.task_id for a in answers])
        self.assertGreaterEqual(answers[0].id, FIRST_ID)
        self.get_state(answers[1].id)
        answer_list = self.get_task_answers(task_id, self.current_user)
        self.assertEqual([answers[1].id, answers[0].id], [a["id"] for a in answer_list])

        # Readmarks and notes
        self.mark_as_read(d, par.get_id())
        readmark = run_sql(select(ReadParagraph).filter_by(doc_id=d.id)).scalars().one()
        self.assertEqual(
            self.current_user.get_personal_group().id, readmark.usergroup_id
        )
        self.post_comment(par, public=True, text="comment")
        note = run_sql(select(UserNote).filter_by(doc_id=d.id)).scalars().one()
        self.assertEqual(d.id, note.doc_id)

        # Views by path and by id
        self.get(d.url)
        self.get(f"/view/{d.id}")
        self.get(f"/manage/{d.id}")

        # A new user can be given a right to the document and can open it
        u, _ = User.create_with_group(
            UserInfo(
                username="bigiduser",
                full_name="Big Id",
                email="bigid@example.com",
                password="pass",
            )
        )
        db.session.flush()
        self.assertGreaterEqual(u.id, FIRST_ID)
        self.assertGreaterEqual(u.get_personal_group().id, FIRST_ID)
        u.grant_access(d, AccessType.view)
        db.session.commit()
        self.login(username="bigiduser", passw="pass", email="bigid@example.com")
        self.get(d.url)
