"""Searching the history of a document."""

import json
import os
import re
import subprocess
import sys
from collections import defaultdict
from collections.abc import Iterator
from dataclasses import dataclass, field

from sqlalchemy import select

from timApp.document.changelogentry import (
    ChangelogEntry,
    OperationType,
    RestoreOperation,
)
from timApp.document.docparagraph import DocParagraph
from timApp.document.document import Document
from timApp.document.version import Version
from timApp.document.version_page import read_hashes
from timApp.timdb.sqa import run_sql
from timApp.user.usergroup import UserGroup
from timApp.util.flask.requesthelper import RouteException

MAX_FOUND_CHANGES = 500
"""How many of the newest changes a search gives."""

MAX_FOUND_PARAGRAPHS = 500
"""How many paragraphs a search for a content gives."""

CONTEXT_LENGTH = 40
"""How many letters are shown before and after the found text."""

MAX_RETURNED_PARAGRAPHS = 5
"""How many found paragraphs are told for returning to a version."""

MAX_SHOWN_MATCH = 200
"""How many letters are shown of the found text."""

REGEXP_SECONDS = 5
"""How long a regular expression may take."""

REGEXP_PROGRAM = """
import json, re, sys
pattern, flags, texts = json.load(sys.stdin)
try:
    finditer = re.compile(pattern, flags).finditer
except (re.error, OverflowError, RecursionError) as e:
    print(json.dumps({"error": str(e)}))
else:
    spans = [
        next((m.span() for m in finditer(t) if m.end() > m.start()), None) for t in texts
    ]
    print(json.dumps({"spans": spans}))
"""
"""Finds the first match of each text. Run in a process of its own."""

Span = tuple[int, int]
"""The beginning and the end of a part of a text."""


@dataclass
class FoundText:
    """A paragraph that has or has had the searched text."""

    par_id: str
    """The id of the paragraph."""

    excerpt: str
    """The found text and some text around it."""

    added: ChangelogEntry
    """The change that brought the text to the document for the last time."""

    removed: ChangelogEntry | None
    """The change after that which removed it, or None if it is still there."""

    last_version: Version
    """The newest version that has the text."""


@dataclass
class ChangedParagraph:
    """What returning to a version did to a paragraph."""

    par_id: str
    """The id of the paragraph."""

    op: str
    """The name of the operation that would do the same to the paragraph."""


@dataclass
class FoundChange:
    """A change that matches the search."""

    change: ChangelogEntry
    """The change."""

    previous: Version | None
    """The version before the change, or None if the change is the first one."""

    paragraphs: list[ChangedParagraph] = field(default_factory=list)
    """The found paragraphs that were changed by returning to a version. There are at
    most MAX_RETURNED_PARAGRAPHS of them."""


@dataclass
class HistorySearch:
    """What was found from the history of a document."""

    changes: list[FoundChange]
    """The found changes from the newest to the oldest."""

    texts: list[FoundText]
    """The found paragraphs, the ones that had the text most recently first."""

    has_more: bool
    """Whether something was left out as there was too much of it."""

    files: list[str] = field(default_factory=list)
    """All the files whose text matches, in the folder of the TIM files. Only for
    administrators."""


class TextMatcher:
    """
    Finds a text or a regular expression from texts.

    A badly written expression can take forever, and it cannot be interrupted. So
    expressions are matched in a process of their own that is stopped after a while.
    """

    def __init__(self, text: str, regexp: bool, ignore_case: bool) -> None:
        """
        Create a matcher.

        :param text: The text to find.
        :param regexp: Whether the text is a regular expression.
        :param ignore_case: Whether the case of the letters does not matter.
        """
        self.pattern = text if regexp else re.escape(text)
        self.regexp = regexp
        self.flags = re.MULTILINE | (re.IGNORECASE if ignore_case else 0)

    def find(self, texts: list[str]) -> list[Span | None]:
        """
        Find the first match of each text.

        :param texts: The texts.
        :return: The beginning and the end of the match in each text, or None if there
            is no match. An empty match does not count.
        :raises RouteException: If the regular expression is invalid or too slow.
        """
        if not self.regexp:
            pattern = re.compile(self.pattern, self.flags)
            return [m.span() if (m := pattern.search(t)) else None for t in texts]
        try:
            process = subprocess.run(
                [sys.executable, "-I", "-S", "-c", REGEXP_PROGRAM],
                input=json.dumps([self.pattern, self.flags, texts]),
                capture_output=True,
                text=True,
                timeout=REGEXP_SECONDS,
                check=True,
            )
        except subprocess.TimeoutExpired:
            raise RouteException("The regular expression is too slow.")
        except subprocess.CalledProcessError:
            raise RouteException("The regular expression could not be used.")
        result = json.loads(process.stdout)
        if "error" in result:
            raise RouteException(f"Invalid regular expression: {result['error']}")
        return [(span[0], span[1]) if span else None for span in result["spans"]]


def search_history(
    doc: Document,
    text: str,
    content: bool,
    regexp: bool = False,
    ignore_case: bool = True,
    list_files: bool = False,
) -> HistorySearch:
    """
    Search the whole history of a document.

    :param doc: The document.
    :param text: The text to search.
    :param content: Whether to search the contents of the paragraphs too.
    :param regexp: Whether the text is a regular expression.
    :param ignore_case: Whether the case of the letters does not matter.
    :param list_files: Whether to list the files whose text matches.
    :return: The changes whose paragraph, user, operation or version matches and the
        paragraphs whose content has had the text.
    :raises RouteException: If the regular expression is invalid or too slow.
    """
    if not text.strip():
        return HistorySearch([], [], False)
    matcher = TextMatcher(text if regexp else text.strip(), regexp, ignore_case)
    entries = doc.get_changelog(-1).entries
    changes = find_changes(doc, entries, matcher)
    texts, texts_left_out, files = (
        find_texts(doc, entries, matcher) if content else ([], False, [])
    )
    return HistorySearch(
        changes[:MAX_FOUND_CHANGES],
        texts,
        texts_left_out or len(changes) > MAX_FOUND_CHANGES,
        files if list_files else [],
    )


def get_returned_paragraphs(
    doc: Document, version: Version, previous: Version, par_ids: set[str]
) -> list[ChangedParagraph]:
    """
    Find out what returning to a version did to paragraphs.

    The change does not tell it, as it is about the whole document.

    :param doc: The document.
    :param version: The version that the return made.
    :param previous: The version before it.
    :param par_ids: The ids of the paragraphs that are of interest.
    :return: The changed ones of the paragraphs.
    """
    before, after = read_hashes(doc, previous), read_hashes(doc, version)
    changed = []
    for par_id in [*after, *(p for p in before if p not in after)]:
        if par_id not in par_ids or before.get(par_id) == after.get(par_id):
            continue
        if par_id not in before:
            op = OperationType.Add
        elif par_id not in after:
            op = OperationType.Delete
        else:
            op = OperationType.Modify
        changed.append(ChangedParagraph(par_id, op.value))
        if len(changed) == MAX_RETURNED_PARAGRAPHS:
            break
    return changed


def find_changes(
    doc: Document, entries: list[ChangelogEntry], matcher: TextMatcher
) -> list[FoundChange]:
    """
    Find the changes whose paragraph, user, operation or version matches.

    Returning to a version matches also if it changed a matching paragraph.

    :param doc: The document.
    :param entries: The changes.
    :param matcher: Finds the searched text. A version must match wholly.
    :return: The matching changes in the same order.
    """
    groups = {
        group_id: name
        for group_id, name in run_sql(
            select(UserGroup.id, UserGroup.name).where(
                UserGroup.id.in_({e.group_id for e in entries})
            )
        )
    }

    def get_versions(e: ChangelogEntry) -> list[str]:
        """
        Get the versions that a change is about.

        :param e: The change.
        :return: The version that the change made and the one that it returned, if any.
        """
        versions = [e.version]
        if isinstance(e.op, RestoreOperation):
            versions.append(e.op.version)
        return [f"{major}.{minor}" for major, minor in versions]

    def get_names(e: ChangelogEntry) -> list[str]:
        """
        Get the texts of a change of which a part may match.

        :param e: The change.
        :return: The paragraph, the operation and the user.
        """
        return [e.par_id or "", e.op.op.value, groups.get(e.group_id, "")]

    texts = list({t for e in entries for t in (*get_versions(e), *get_names(e))})
    spans = dict(zip(texts, matcher.find(texts)))
    par_ids = {e.par_id for e in entries if e.par_id and spans[e.par_id]}
    older = [*(e.version for e in entries[1:]), None]
    found = []
    for e, previous in zip(entries, older):
        paragraphs = (
            get_returned_paragraphs(doc, e.version, previous, par_ids)
            if par_ids and previous and isinstance(e.op, RestoreOperation)
            else []
        )
        if (
            paragraphs
            or any(spans[t] for t in get_names(e))
            or any(spans[t] == (0, len(t)) for t in get_versions(e))
        ):
            found.append(FoundChange(e, previous, paragraphs))
    return found


def read_texts(doc: Document) -> Iterator[tuple[str, str, str]]:
    """
    Read all the saved texts of the paragraphs, also of the deleted ones.

    :param doc: The document.
    :return: The id, hash and text of the paragraph versions.
    """
    folder = os.path.dirname(DocParagraph._get_base_path(doc, "x"))
    if not os.path.isdir(folder):
        return
    with os.scandir(folder) as pars:
        for par in pars:
            if not par.is_dir():
                continue
            with os.scandir(par.path) as versions:
                for version in versions:
                    # The newest version has also a link to it.
                    if version.is_symlink() or not version.is_file():
                        continue
                    try:
                        with open(version.path, encoding="utf-8") as f:
                            markdown = json.load(f).get("md", "")
                    except (ValueError, OSError):
                        continue
                    yield par.name, version.name, markdown


def get_context(markdown: str, span: Span) -> str:
    """
    Get the found text with some text around it.

    :param markdown: The text of the paragraph.
    :param span: The place of the found text.
    :return: The part of the text on one line.
    """
    begin = max(span[0] - CONTEXT_LENGTH, 0)
    end = min(span[1], span[0] + MAX_SHOWN_MATCH) + CONTEXT_LENGTH
    part = " ".join(markdown[begin:end].split())
    return f"{'…' if begin else ''}{part}{'…' if end < len(markdown) else ''}"


def find_texts(
    doc: Document, entries: list[ChangelogEntry], matcher: TextMatcher
) -> tuple[list[FoundText], bool, list[str]]:
    """
    Find the paragraphs that have had a text and when they last had it.

    :param doc: The document.
    :param entries: All the changes of the document from the newest to the oldest.
    :param matcher: Finds the searched text.
    :return: The paragraphs, whether some of them were left out, and all the files
        whose text matches. There are also files that no version uses, such as the
        backup copies.
    """
    saved = list(read_texts(doc))
    found: dict[str, dict[str, str]] = defaultdict(dict)
    for (par_id, par_hash, md), span in zip(saved, matcher.find([t[2] for t in saved])):
        if span:
            found[par_id][par_hash] = get_context(md, span)
    # The state of a paragraph can change only in these.
    changes: dict[str, list[int]] = defaultdict(list)
    returns = []
    for i, e in enumerate(entries):
        if isinstance(e.op, RestoreOperation):
            returns.append(i)
        elif e.par_id in found:
            changes[e.par_id].append(i)
    # The dictionary is in the order of the newest change.
    picked = list(changes)[:MAX_FOUND_PARAGRAPHS]
    places = {p: sorted({*changes[p], *returns}) for p in picked}

    states: dict[int, dict[str, str]] = {}
    for i in sorted({i for indexes in places.values() for i in indexes}):
        states[i] = {}
        for line in doc.get_doc_lines(entries[i].version):
            par_id, _, par_hash = line.rstrip("\n").partition("/")
            if par_hash in found.get(par_id, ()):
                states[i][par_id] = par_hash

    files = sorted(
        f"pars/{doc.doc_id}/{par_id}/{name}"
        for par_id, names in found.items()
        for name in names
    )
    texts = []
    for par_id, indexes in places.items():
        having = [n for n, i in enumerate(indexes) if par_id in states[i]]
        if not having:
            continue
        having_set = set(having)
        newest = first = having[0]
        while first + 1 in having_set:
            first += 1
        removed = indexes[newest - 1] if newest else None
        texts.append(
            FoundText(
                par_id=par_id,
                excerpt=found[par_id][states[indexes[newest]][par_id]],
                added=entries[indexes[first]],
                removed=None if removed is None else entries[removed],
                last_version=entries[0 if removed is None else removed + 1].version,
            )
        )
    texts.sort(key=lambda t: t.last_version, reverse=True)
    return texts, len(changes) > len(picked), files
