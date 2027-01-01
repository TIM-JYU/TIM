"""The page that shows one version of a document and can return to it."""

from collections.abc import Iterator
from dataclasses import dataclass
from difflib import SequenceMatcher

from timApp.document.changelogentry import (
    ChangelogEntry,
    ModifyOperation,
    RestoreOperation,
)
from timApp.document.docinfo import DocInfo
from timApp.document.docparagraph import DocParagraph
from timApp.document.document import Document
from timApp.document.documentwriter import DocumentWriter
from timApp.document.version import Version
from timApp.util.flask.requesthelper import NotExist

MAX_LISTED_VERSIONS = 1000
"""How many of the newest versions can be picked for comparing."""

EXCERPT_LENGTH = 40
"""How many letters of a paragraph are shown in the list of the versions."""

SAME_SAVE_SECONDS = 3
"""The longest time between two changes of the same save."""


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


def get_excerpt(p: DocParagraph) -> str:
    """
    Get the beginning of a paragraph for recognizing it.

    :param p: The paragraph.
    :return: The beginning of the text on one line. The type is before it if the
        paragraph has settings or a plugin.
    """
    lines = p.get_markdown().strip().splitlines()
    if lines and lines[0].startswith("```"):
        lines = [line for line in lines[1:] if not line.startswith("```")]
    text = " ".join(" ".join(lines).split())
    if len(text) > EXCERPT_LENGTH:
        text = text[:EXCERPT_LENGTH].rstrip() + "…"
    kind = "settings" if p.is_setting() else p.get_attr("plugin")
    return f"({kind}) {text}".strip() if kind else text


@dataclass
class ListedVersion:
    """A version in the list of the versions."""

    entry: ChangelogEntry
    """The change that made the version."""

    excerpt: str = ""
    """The beginning of the changed paragraph."""

    @property
    def returned_to(self) -> Version | None:
        """
        Get the version that the change returned.

        :return: The version, or None if the change was not a return.
        """
        op = self.entry.op
        return op.version if isinstance(op, RestoreOperation) else None


class ExcerptReader:
    """Reads the beginnings of the paragraphs of changes, each text once."""

    def __init__(self, doc: Document) -> None:
        """
        Create a reader.

        :param doc: The document.
        """
        self.doc = doc
        self.known: dict[tuple[str, str | None], str] = {}

    def read(self, entry: ChangelogEntry) -> str:
        """
        Read the beginning of the paragraph that a change is about.

        :param entry: The change.
        :return: The text of the changed version. Old changes do not tell which
            version was added or deleted, so for them it is the newest text. Empty
            if the text is not saved.
        """
        op = entry.op
        par_hash = op.new_hash if isinstance(op, ModifyOperation) else entry.par_hash
        key = (entry.par_id, par_hash)
        if key not in self.known:
            self.known[key] = self._read(entry.par_id, par_hash)
        return self.known[key]

    def _read(self, par_id: str, par_hash: str | None) -> str:
        """
        Read the beginning of a paragraph version from the disk.

        :param par_id: The id of the paragraph.
        :param par_hash: The hash of the version, or None for the newest one.
        :return: The beginning, or an empty text if it is not saved.
        """
        if not par_id:
            return ""
        if DocParagraph.is_stored(self.doc, par_id, par_hash):
            return get_excerpt(DocParagraph.get(self.doc, par_id, str(par_hash)))
        if DocParagraph.is_stored(self.doc, par_id, "current"):
            return get_excerpt(DocParagraph.get_latest(self.doc, par_id))
        return ""


def group_by_save(versions: list[ListedVersion]) -> list[list[ListedVersion]]:
    """
    Group the versions that one save has made.

    The changelog does not tell it, so it is concluded from the user and the time.

    :param versions: The versions from the newest to the oldest.
    :return: The groups in the same order.
    """
    groups: list[list[ListedVersion]] = []
    for v in versions:
        later = groups[-1][-1].entry if groups else None
        if (
            later
            and later.group_id == v.entry.group_id
            and (later.time - v.entry.time).total_seconds() <= SAME_SAVE_SECONDS
        ):
            groups[-1].append(v)
        else:
            groups.append([v])
    return groups


@dataclass
class VersionPage:
    """What the page of a version shows."""

    version: Version
    current: Version
    compared: Version
    shown: ListedVersion | None
    """The change that made the version, if it is in the changelog."""

    previous: Version | None
    next: Version | None
    listed: list[list[ListedVersion]]
    """The versions that can be picked for comparing by save, the newest first."""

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
    reader = ExcerptReader(doc)
    listed = [
        ListedVersion(e, reader.read(e))
        for i, e in enumerate(entries)
        if i < MAX_LISTED_VERSIONS or e.version == compared
    ]
    return VersionPage(
        version=version,
        current=current,
        compared=compared,
        shown=(
            None
            if index is None
            else ListedVersion(entries[index], reader.read(entries[index]))
        ),
        previous=versions[index + 1]
        if index is not None and versions[index + 1 :]
        else None,
        next=versions[index - 1] if index else None,
        listed=group_by_save(listed),
        text=text,
        diff=list(diff_lines(other_text, text)),
        missing=missing,
    )
