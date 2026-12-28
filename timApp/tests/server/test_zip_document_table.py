"""Checks both columns of zip_decisions.DOCUMENT_TABLE with real syncs.

Every possible row of the table gets a document named by its states, such as
d120, and one sync is run. The words in the documents tell where their text
came from.
"""

import os
import tempfile
import time
from pathlib import Path
from typing import Any
from unittest.mock import patch

from timApp.document.docentry import DocEntry
from timApp.item import tim_sync
from timApp.item.zip_decisions import (
    DOCUMENT_TABLE,
    Action,
    DocumentStates,
    OtherSide,
)
from timApp.tests.server import test_zip_push
from timApp.tests.server.timroutetest import TimRouteTest
from timApp.timdb.sqa import db

BASE, HERE, OTHER = "basetext", "heretext", "othertext"
"""The words of the common version and of the changes of each side."""

Words = set[str] | None
"""The words that a document has; None if there is no document."""

ROWS = {
    states: row
    for states, row in DOCUMENT_TABLE.items()
    if row[0] is not Action.IMPOSSIBLE
}
"""The possible rows of the table."""


def words_of(text: str | None) -> Words:
    """Find the words in a document.

    :param text: The text, or None if there is no document.
    :return: The words that it has.
    """
    return None if text is None else {w for w in (BASE, HERE, OTHER) if w in text}


def words_before(base: int, state: int, change: str) -> Words:
    """Give the words that a side has before the sync.

    :param base: Whether there is a common version.
    :param state: The state of the side.
    :param change: The word that the side adds.
    :return: The words, or None if the side has no document.
    """
    if state == 0:
        return None
    return ({BASE} if base else set()) | ({change} if state == 2 else set())


def words_here(action: Action, here: Words, other: Words) -> Words:
    """Give the words that the document must have here after an action.

    :param action: The action of the table.
    :param here: The words here before the sync.
    :param other: The words on the other side before the sync.
    :return: The words, or None if there must be no document.
    """
    if action in (Action.TRASH, Action.NOT_RECREATED):
        return None
    if action in (Action.CREATE, Action.CREATE_AGAIN, Action.TAKE_ZIP):
        return other
    if action in (Action.MERGE, Action.MERGE_WITHOUT_BASE):
        return (here or set()) | (other or set())
    return here


class DocumentTableTest(TimRouteTest):
    """One sync of all the rows, between two TIMs and with tim_sync."""

    def setUp(self) -> None:
        """Makes the folder that receives the ZIP, and serves this TIM over HTTP."""
        super().setUp()
        self.login_test1()
        name = self._testMethodName
        self.here = self.get_personal_item_path(f"{name}-here")
        self.create_folder(self.here)
        key = self.json_post(
            "/settings/personalApiKeys",
            {
                "name": name,
                "pin": "test",
                "target": self.get_personal_item_path("").rstrip("/"),
            },
        )["key"]
        server, thread, self.remote = test_zip_push.ZipPushTest.start_remote(
            self.here, key
        )
        self.addCleanup(server.server_close)
        self.addCleanup(thread.join)
        self.addCleanup(server.shutdown)

    @staticmethod
    def text_in(folder: str, name: str) -> str | None:
        """Read a document of TIM.

        :param folder: Path of the folder.
        :param name: Name of the document.
        :return: The text, or None if there is no document.
        """
        db.session.expire_all()
        doc = DocEntry.find_by_path(f"{folder}/{name}")
        return None if doc is None else doc.document.export_markdown()

    def change_in(
        self, folder: str, name: str, base: int, state: int, word: str
    ) -> None:
        """Bring a document of TIM to a state.

        :param folder: Path of the folder.
        :param name: Name of the document.
        :param base: Whether the document is there now, as the common version.
        :param state: The state to bring it to.
        :param word: The word to add if it changes.
        """
        path = f"{folder}/{name}"
        if state == 2 and not base:
            self.try_create_doc(path, initial_par=word)
            return
        doc = DocEntry.find_by_path(path)
        if state == 0 and doc is not None:
            self.json_delete(f"/documents/{doc.id}")
        elif state == 2 and doc is not None:
            doc.document.add_paragraph(word)
            doc.update_last_modified()
            db.session.commit()

    def check_rows(self, other_text: dict[str, str | None], reported: set[str]) -> None:
        """Compare both sides after the sync with the table.

        :param other_text: The text of each document on the other side.
        :param reported: The documents that the user was told to be skipped.
        """
        for states, (action, other_side) in ROWS.items():
            base, state_here, state_other = states
            name = doc_name(states)
            before_here = words_before(base, state_here, HERE)
            before_other = words_before(base, state_other, OTHER)
            result = words_here(action, before_here, before_other)
            expected = {
                OtherSide.NOTHING: before_other,
                OtherSide.TAKE: result,
                OtherSide.CREATE: result,
                OtherSide.TRASH: None,
            }[other_side]
            with self.subTest(states=states, side="here", action=action):
                self.assertEqual(result, words_of(self.text_in(self.here, name)))
            with self.subTest(states=states, side="other", action=other_side):
                self.assertEqual(expected, words_of(other_text[name]))
            with self.subTest(states=states, side="report"):
                self.assertEqual(action is Action.KEEP_AND_REPORT, name in reported)

    def test_between_two_tims(self) -> None:
        """A sync of a folder to another TIM: the other TIM is here in the table,
        as it gets the ZIP first."""
        other = f"{self.here.removesuffix('-here')}-other"
        self.create_folder(other)
        for states in ROWS:
            if states[0]:
                self.try_create_doc(f"{other}/{doc_name(states)}", initial_par=BASE)
        url = f"/manage/zip-push/{self.folder_at(other).id}"
        with self.temp_config(
            {"ZIP_PUSH_ALLOW_HTTP": True, "ZIP_PUSH_ALLOWED_NETWORKS": ["127.0.0.1"]}
        ):
            self.json_post(url, {**self.remote, "force": True})
            for states in ROWS:
                name = doc_name(states)
                self.change_in(self.here, name, states[0], states[1], HERE)
                self.change_in(other, name, states[0], states[2], OTHER)
            result = self.json_post(f"{url}/sync", self.remote)
        self.check_rows(
            {n: self.text_in(other, n) for n in map(doc_name, ROWS)},
            {item["path"] for item in result["push"]["skipped"]},
        )

    def use_finnish_time(self) -> None:
        """Run the rest of the test as on a computer in Finland: tim_sync writes the
        times of the files in the time of the computer, and TIM reads them as
        Finnish time."""
        zone = patch.dict(os.environ, {"TZ": "Europe/Helsinki"})
        zone.start()
        time.tzset()
        self.addCleanup(time.tzset)
        self.addCleanup(zone.stop)

    def test_with_tim_sync(self) -> None:
        """A sync of a local folder with the script tim_sync."""
        self.use_finnish_time()
        for states in ROWS:
            if states[0]:
                self.try_create_doc(f"{self.here}/{doc_name(states)}", initial_par=BASE)
        config = {k: self.remote[k] for k in ("url", "folder", "username")}
        reported: set[str] = set()
        show = tim_sync.print_push_result

        def print_result(raw: bytes, *args: Any) -> None:
            """Print the result as the script does, and keep what it reports.

            :param raw: The result.
            :param args: Passed on.
            """
            reported.update(tim_sync.not_fully_pushed_paths(raw)[0])
            show(raw, *args)

        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            tim_sync.do_pull(root, config, self.remote["key"], "test")
            for states in ROWS:
                name = doc_name(states)
                self.change_in(self.here, name, states[0], states[1], HERE)
                file = root / name
                if states[2] == 0:
                    file.unlink(missing_ok=True)
                elif states[2] == 2:
                    old = file.read_text(encoding="utf-8") if states[0] else ""
                    file.write_text(f"{old}\n#-\n{OTHER}\n", encoding="utf-8")
                    # The times in a ZIP are to two seconds.
                    os.utime(file, (time.time() + 10,) * 2)
            with patch.object(tim_sync, "print_push_result", print_result):
                self.assertTrue(
                    tim_sync.do_sync(root, config, self.remote["key"], "test")
                )
            files = {n: root / n for n in map(doc_name, ROWS)}
            texts = {
                n: f.read_text(encoding="utf-8") if f.is_file() else None
                for n, f in files.items()
            }
        self.check_rows(texts, reported)


def doc_name(states: DocumentStates) -> str:
    """Name the document of a row.

    :param states: The states in the Base, here and in the ZIP.
    :return: The name, such as d120.
    """
    return "d" + "".join(map(str, states))
