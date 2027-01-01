"""The page that shows one version of a document and can return to it."""

from collections.abc import Iterator
from dataclasses import dataclass
from difflib import SequenceMatcher

from timApp.document.changelogentry import ChangelogEntry
from timApp.document.docinfo import DocInfo
from timApp.document.docparagraph import DocParagraph
from timApp.document.document import Document
from timApp.document.documentwriter import DocumentWriter
from timApp.document.version import Version
from timApp.util.flask.requesthelper import NotExist

MAX_LISTED_VERSIONS = 1000
"""How many of the newest versions can be picked for comparing."""


@dataclass
class DiffLine:
    """A line of the differences of two texts."""

    kind: str
    """Is the line "added", "deleted" or "same", or the "gap" between two places."""

    text: str = ""


def diff_lines(old: str, new: str) -> Iterator[DiffLine]:
    """
    Compare two texts by lines.

    HtmlDiff would also compare the letters of the changed lines, which may take
    minutes when a long document has been replaced.

    :param old: The text whose own lines are "deleted".
    :param new: The text whose own lines are "added".
    :return: The changed lines and some lines around them.
    """
    a, b = old.splitlines(), new.splitlines()
    for i, group in enumerate(SequenceMatcher(None, a, b).get_grouped_opcodes(3)):
        if i > 0:
            yield DiffLine("gap")
        for tag, i1, i2, j1, j2 in group:
            if tag == "equal":
                yield from (DiffLine("same", line) for line in a[i1:i2])
            else:
                yield from (DiffLine("deleted", line) for line in a[i1:i2])
                yield from (DiffLine("added", line) for line in b[j1:j2])


def parse_version(text: str) -> Version:
    """
    Parse a version such as "60.1".

    :param text: The major and the minor number separated by a dot.
    :return: The version.
    :raises NotExist: If the text is not a version.
    """
    major, _, minor = text.partition(".")
    if not (major.isdecimal() and minor.isdecimal()):
        raise NotExist("This document version does not exist.")
    return int(major), int(minor)


def get_version_text(doc: Document, version: Version) -> tuple[str, int]:
    """
    Get the text of a version of a document.

    Reading a paragraph whose text is not saved would try to repair the document, so
    those are left out.

    :param doc: The document.
    :param version: The version.
    :return: The text with the ids of the paragraphs, and the number of the
        paragraphs whose text is not saved.
    :raises NotExist: If there is no such version.
    """
    if not Document.version_exists(doc.doc_id, version):
        raise NotExist("This document version does not exist.")
    unsaved = set(doc.get_unsaved_par_ids(version))
    pairs = [
        line.rstrip("\n").split("/")
        for line in doc.get_doc_lines(version)
        if "/" in line
    ]
    pars = [
        DocParagraph.get(doc, par_id, par_hash).dict()
        for par_id, par_hash, *_ in pairs
        if par_id not in unsaved
    ]
    return DocumentWriter(pars).get_text(), len(unsaved)


@dataclass
class VersionPage:
    """What the page of a version shows."""

    version: Version
    current: Version
    compared: Version
    entry: ChangelogEntry | None
    """The change that made the version, if it is in the changelog."""

    previous: Version | None
    next: Version | None
    listed: list[ChangelogEntry]
    """The versions that can be picked for comparing, the newest first."""

    text: str
    diff: list[DiffLine]
    """What returning from the compared version to this one would change."""

    missing: int
    """The number of the paragraphs whose text in the version is not saved."""


def get_version_page(d: DocInfo, version: Version, compare: str | None) -> VersionPage:
    """
    Collect what the page of a version shows.

    :param d: The document.
    :param version: The version to show.
    :param compare: The version to compare with, or None for the current one.
    :return: The contents of the page.
    :raises NotExist: If one of the versions does not exist.
    """
    doc = Document(d.id)
    current = doc.get_version()
    compared = parse_version(compare) if compare else current
    entries = doc.get_changelog(-1).entries
    versions = [e.version for e in entries]
    index = versions.index(version) if version in versions else None
    text, missing = get_version_text(doc, version)
    other_text, _ = get_version_text(doc, compared)
    return VersionPage(
        version=version,
        current=current,
        compared=compared,
        entry=None if index is None else entries[index],
        previous=versions[index + 1]
        if index is not None and versions[index + 1 :]
        else None,
        next=versions[index - 1] if index else None,
        listed=entries[:MAX_LISTED_VERSIONS],
        text=text,
        diff=list(diff_lines(other_text, text)),
        missing=missing,
    )
