"""Tests for converting a TIM to its own machine range (timApp.timdb.machine_id_convert)."""

import json
from pathlib import Path
from unittest.mock import patch

from sqlalchemy import select

from timApp.admin.machine_id_cli import machine_id_cli
from timApp.answer.answer import Answer
from timApp.answer.answers import save_answer
from timApp.document.docentry import DocEntry
from timApp.document.document import Document
from timApp.item.block import Block, BlockType
from timApp.plugin.taskid import TaskId
from timApp.readmark.readings import mark_read
from timApp.readmark.readparagraph import ReadParagraph
from timApp.tests.db.timdbtest import TimDbTest
from timApp.tim_app import app
from timApp.timdb.dbaccess import get_files_path
from timApp.timdb.machine_id import (
    NUMBERS_PER_MACHINE,
    sequence_problems,
    sequence_states,
)
from timApp.timdb.machine_id_convert import (
    ConversionError,
    Converter,
    KeepGroup,
    KeepUser,
    shift_id,
)
from timApp.timdb.sqa import db
from timApp.upload.uploadedfile import UploadedFile
from timApp.user.user import User
from timApp.user.usergroup import UserGroup
from timApp.user.users import create_anonymous_user

MACHINE = 100
"""The machine converted to."""

OFFSET = MACHINE * NUMBERS_PER_MACHINE
"""How much the positive ids grow."""


class ConvertTest(TimDbTest):
    """Converts a small TIM with documents, references, an image, an answer
    and a temporary user, and checks that everything moved together."""

    @staticmethod
    def make_converter() -> Converter:
        """Creates a converter for the test database.

        :return: A converter that leaves /cache and Redis alone.
        """
        return Converter(db.session.connection(), MACHINE, get_files_path(), None)

    def test_shift_id(self) -> None:
        """0 stays, positive ids grow, negative ids decrease."""
        self.assertEqual(0, shift_id(0, OFFSET))
        self.assertEqual(OFFSET + 5, shift_id(5, OFFSET))
        self.assertEqual(-OFFSET - 5, shift_id(-5, OFFSET))
        self.assertEqual(OFFSET + 5, shift_id(OFFSET + 5, OFFSET))

    def test_machine_0_is_never_converted(self) -> None:
        """Production cannot be converted."""
        with self.assertRaises(ConversionError):
            Converter(db.session.connection(), 0, get_files_path(), None)

    def test_convert(self) -> None:
        """A dry run changes nothing; the real run moves ids and references."""
        target = DocEntry.create(
            "convert/target", self.test_user_1.get_personal_group()
        )
        target.document.add_text("``` {#t1 plugin=textfield}\n```")
        source = DocEntry.create(
            "convert/source", self.test_user_1.get_personal_group()
        )
        t, s = target.id, source.id
        source.document.add_paragraph(
            f"See [target](/view/{t}), task {t}.t1, {t}.unknown and $1.count",
        )
        source.document.add_paragraph(
            "", attrs={"rd": str(t), "rp": target.document.get_paragraphs()[0].get_id()}
        )
        source.document.add_paragraph(
            f"fields:\n - {t}.f1=a\n - tally:{t}.total_points=b\nstem: 2.D text",
        )
        image = UploadedFile.save_new("a.png", BlockType.Image, file_data=b"png")
        image.block.set_owner(self.test_user_1.get_personal_group())
        task_id = TaskId.parse(f"{t}.t1")
        answer = save_answer(
            [self.test_user_1], task_id, {"file": f"/uploads/{t}/t1/x/1/a.txt"}, None
        )
        assert answer is not None
        temp_user = create_anonymous_user("convtest", "Conversion test")
        reader = self.test_user_1.get_personal_group().id
        mark_read(reader, source.document, source.document.get_paragraphs()[0])
        prefs = self.test_user_1.get_prefs()
        prefs.style_doc_ids = [s]
        self.test_user_1.set_prefs(prefs)
        db.session.commit()
        image_id, answer_id, temp_id = image.id, answer.id, temp_user.id
        read_id = db.session.scalars(
            select(ReadParagraph.id).where(ReadParagraph.usergroup_id == reader)
        ).one()
        user_id = self.test_user_1.id
        group_id = self.test_user_1.get_personal_group().id
        image_dir = get_files_path() / "blocks" / "images" / str(image_id)
        self.assertTrue(image_dir.is_dir())

        converter = self.make_converter()
        converter.check_preconditions(allow_other_connections=True)
        dry = converter.run(dry_run=True)
        db.session.rollback()
        self.assertGreater(dry.renamed_dirs, 0)
        self.assertTrue(image_dir.is_dir())
        self.assertIsNotNone(db.session.get(Block, t))

        converter = self.make_converter()
        report = converter.run(dry_run=False)
        db.session.commit()
        db.session.expire_all()

        new_t, new_s = t + OFFSET, s + OFFSET
        self.assertIsNone(db.session.get(Block, t))
        found_target = DocEntry.find_by_path("convert/target")
        assert found_target is not None
        self.assertEqual(new_t, found_target.id)
        found_source = DocEntry.find_by_path("convert/source")
        assert found_source is not None
        self.assertEqual(new_s, found_source.id)
        pars = Document(new_s).get_paragraphs()
        self.assertIn(f"/view/{new_t}", pars[0].get_markdown())
        self.assertIn(f"task {new_t}.t1,", pars[0].get_markdown())
        self.assertIn(f" {t}.unknown and $1.count", pars[0].get_markdown())
        self.assertEqual(str(new_t), pars[1].get_attr("rd"))
        self.assertEqual(
            f"fields:\n - {new_t}.f1=a\n - tally:{new_t}.total_points=b\nstem: 2.D text",
            pars[2].get_markdown(),
        )
        self.assertEqual([f"{t}.unknown"], [p.split(": ")[1] for p in report.to_check])
        self.assertTrue(
            (get_files_path() / "blocks" / "images" / str(image_id + OFFSET)).is_dir()
        )
        self.assertFalse(image_dir.exists())

        a = db.session.get(Answer, answer_id + OFFSET)
        read = db.session.get(ReadParagraph, read_id + OFFSET)
        assert read is not None
        self.assertEqual(
            (reader + OFFSET, s + OFFSET), (read.usergroup_id, read.doc_id)
        )
        assert a is not None
        self.assertEqual(f"{new_t}.t1", a.task_id)
        self.assertIn(f"/uploads/{new_t}/", a.content)
        self.assertEqual([user_id + OFFSET], [u.id for u in a.users_all])

        self.assertIsNotNone(db.session.get(User, temp_id - OFFSET))
        self.assertIsNotNone(db.session.get(User, 0))
        user = db.session.get(User, user_id + OFFSET)
        assert user is not None
        self.assertEqual([new_s], user.get_prefs().style_doc_ids)

        log = get_files_path() / "docs" / str(new_s) / "changelog"
        groups = {json.loads(line)["group_id"] for line in log.read_text().splitlines()}
        self.assertEqual({group_id + OFFSET}, groups)

        conn = db.session.connection()
        self.assertEqual([], sequence_problems(sequence_states(conn), MACHINE))
        new_doc = DocEntry.create("convert/new", self.test_user_1.get_personal_group())
        db.session.commit()
        self.assertGreater(new_doc.id, new_s)
        self.assertLess(new_doc.id, OFFSET + NUMBERS_PER_MACHINE)
        new_temp = create_anonymous_user("convtest", "Conversion test")
        db.session.commit()
        self.assertEqual(temp_id - OFFSET - 1, new_temp.id)

        with self.assertRaises(ConversionError):
            Converter(
                db.session.connection(), MACHINE, get_files_path(), None
            ).check_preconditions(allow_other_connections=True)
        self.assertEqual(
            0,
            len(
                db.session.scalars(
                    select(Block.id).where(Block.id.between(1, NUMBERS_PER_MACHINE - 1))
                ).all()
            ),
        )


def file_contents(root: Path) -> dict[str, bytes]:
    """Reads the documents in the files.

    :param root: The root of the TIM files.
    :return: The content of each file by path.
    """
    return {
        f.relative_to(root).as_posix(): f.read_bytes()
        for kind in ("docs", "pars")
        for f in (root / kind).rglob("*")
        if f.is_file()
    }


class ConvertFailsTest(TimDbTest):
    """A conversion whose database changes cannot be committed."""

    def test_files_are_restored(self) -> None:
        """The command gives the files their old names and content back."""
        doc = DocEntry.create("convert/fails", self.test_user_1.get_personal_group())
        doc.document.add_paragraph(f"See [me](/view/{doc.id})")
        db.session.commit()
        doc_id = doc.id
        before = file_contents(get_files_path())
        converted: list[dict[str, bytes]] = []

        def failing_commit() -> None:
            """Fails like a commit, after the files have been converted.

            :raises RuntimeError: Always.
            """
            converted.append(file_contents(get_files_path()))
            raise RuntimeError("no commit")

        with (
            patch.dict(app.config, {"TIM_MACHINE_ID": -1}),
            patch("timApp.admin.machine_id_cli.rclient"),
            patch("timApp.admin.machine_id_cli.cache_folder_path", None),
            patch.object(db.session, "commit", failing_commit),
        ):
            result = app.test_cli_runner().invoke(
                machine_id_cli,
                ["convert", str(MACHINE), "--yes", "--allow-connections"],
            )
        self.assertIsInstance(result.exception, RuntimeError)
        self.assertIn("the files are as before", result.output)
        self.assertEqual(1, len(converted))
        self.assertNotEqual(before, converted[0])
        self.assertEqual(before, file_contents(get_files_path()))
        self.assertIsNotNone(db.session.get(Block, doc_id))


class ConvertKeepUserTest(TimDbTest):
    """A developer's own account gets its ids in production."""

    def test_keep_user(self) -> None:
        """The user, its personal group and the owner of its documents get the given ids."""
        group = self.test_user_1.get_personal_group()
        doc = DocEntry.create("convert/own", group)
        doc.document.add_paragraph("own text")
        db.session.commit()
        user_id, group_id, doc_id = self.test_user_1.id, group.id, doc.id
        other_id = self.test_user_2.id
        given_user, given_group = 1000001, 1000002
        converter = Converter(
            db.session.connection(),
            MACHINE,
            get_files_path(),
            None,
            keep_users=[KeepUser.parse(f"testuser1={given_user}:{given_group}")],
            keep_groups=[KeepGroup.parse("Administrators=803")],
        )
        report = converter.run(dry_run=False)
        db.session.commit()
        db.session.expire_all()
        self.assertEqual(2, len(report.kept_users))
        self.assertEqual(803, UserGroup.get_admin_group().id)
        self.assertIsNone(db.session.get(User, user_id + OFFSET))
        user = db.session.get(User, given_user)
        assert user is not None
        self.assertEqual("testuser1", user.name)
        personal = user.get_personal_group()
        self.assertEqual(given_group, personal.id)
        d = DocEntry.find_by_id(doc_id + OFFSET)
        assert d is not None
        self.assertEqual([given_group], [g.id for g in d.owners])
        log = get_files_path() / "docs" / str(doc_id + OFFSET) / "changelog"
        groups = {json.loads(line)["group_id"] for line in log.read_text().splitlines()}
        self.assertEqual({given_group}, groups)
        other = db.session.get(User, other_id + OFFSET)
        self.assertIsNotNone(other)

    def test_bad_keep_user(self) -> None:
        """A wrong form or an unknown user stops the conversion."""
        with self.assertRaises(ConversionError):
            KeepUser.parse("testuser1=1")
        with self.assertRaises(ConversionError):
            KeepGroup.parse("Administrators")
        converter = Converter(
            db.session.connection(),
            MACHINE,
            get_files_path(),
            None,
            keep_users=[KeepUser("nobody", 1, 2)],
        )
        with self.assertRaises(ConversionError):
            converter.run(dry_run=True)
        db.session.rollback()
