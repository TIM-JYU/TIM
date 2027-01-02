"""The page that shows one version of a document and can return to it."""

from collections.abc import Iterable, Iterator
import re
from dataclasses import dataclass, field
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
"""How many of the newest versions can be picked."""

EXCERPT_LENGTH = 40
"""How many letters of a paragraph are shown in the list of the versions."""

WORDS = re.compile(r"\w+|\s+|[^\w\s]")
"""Splits a line to words, spaces and other characters."""

MIN_LIKENESS = 0.5
"""How big a part of the words must be the same in a line that has been edited."""

MAX_COMPARING_WORK = 2_000_000
"""The limit for comparing the words of the changed lines of a page, about a second."""


@dataclass
class DiffPart:
    """A part of a line."""

    text: str
    changed: bool = False
    """Is the part different in the line of the other text."""


@dataclass
class DiffLine:
    """A line of the differences of two texts."""

    kind: str
    """Is the line "added", "deleted" or "same", or the "gap" between two places."""

    parts: list[DiffPart] = field(default_factory=list)
    old_number: int | None = None
    new_number: int | None = None

    @property
    def text(self) -> str:
        """
        Get the text of the line.

        :return: The text of all the parts.
        """
        return "".join(p.text for p in self.parts)


class WordComparer:
    """
    Compares the words of changed lines.

    Comparing takes time in proportion to the product of the numbers of the words, so
    there is a limit for the whole page. After it the lines are shown as wholly changed.
    """

    def __init__(self) -> None:
        """Create a comparer for one page."""
        self.left = MAX_COMPARING_WORK

    def compare(
        self, old: str, new: str
    ) -> tuple[list[DiffPart], list[DiffPart]] | None:
        """
        Compare two lines.

        :param old: The old line.
        :param new: The new line.
        :return: The parts of both lines, or None if the lines are not alike or the
            limit has been reached.
        """
        if self.left <= 0:
            return None
        a, b = WORDS.findall(old), WORDS.findall(new)
        # Also looking for a line that is alike takes time.
        self.left -= len(a) + len(b) + 1
        matcher = SequenceMatcher(None, a, b, autojunk=False)
        if not a or not b or matcher.quick_ratio() < MIN_LIKENESS:
            return None
        work = len(a) * len(b)
        if work > self.left:
            return None
        self.left -= work
        if matcher.ratio() < MIN_LIKENESS:
            return None
        old_parts, new_parts = [], []
        for tag, i1, i2, j1, j2 in matcher.get_opcodes():
            changed = tag != "equal"
            if i1 < i2:
                old_parts.append(DiffPart("".join(a[i1:i2]), changed))
            if j1 < j2:
                new_parts.append(DiffPart("".join(b[j1:j2]), changed))
        return old_parts, new_parts


def changed_lines(
    old: list[str], new: list[str], i: int, j: int, words: WordComparer
) -> Iterator[DiffLine]:
    """
    Show lines that have been replaced by others.

    A line is followed by the line that it has become, if there is one alike.

    :param old: The deleted lines.
    :param new: The added lines.
    :param i: The number of the first deleted line.
    :param j: The number of the first added line.
    :param words: Compares the lines.
    :return: The deleted and added lines.
    """

    def added(begin: int, end: int) -> Iterator[DiffLine]:
        """
        Show added lines that are not like any deleted line.

        :param begin: The index of the first line.
        :param end: The index after the last line.
        :return: The lines.
        """
        for k in range(begin, end):
            yield DiffLine("added", [DiffPart(new[k])], new_number=j + k)

    done = 0
    for n, line in enumerate(old):
        for k in range(done, len(new)):
            if parts := words.compare(line, new[k]):
                yield from added(done, k)
                yield DiffLine("deleted", parts[0], old_number=i + n)
                yield DiffLine("added", parts[1], new_number=j + k)
                done = k + 1
                break
        else:
            yield DiffLine("deleted", [DiffPart(line)], old_number=i + n)
    yield from added(done, len(new))


def diff_lines(old: str, new: str, whole: bool = False) -> Iterator[DiffLine]:
    """
    Compare two texts by lines, and the changed lines by words.

    HtmlDiff would compare the letters of all the changed lines, which may take
    minutes when a long document has been replaced.

    :param old: The text whose own lines are "deleted".
    :param new: The text whose own lines are "added".
    :param whole: Whether to show also the lines that are far from the changes.
    :return: The changed lines and the lines around them.
    """
    a, b = old.splitlines(), new.splitlines()
    matcher = SequenceMatcher(None, a, b)
    words = WordComparer()
    groups: Iterable[list[tuple[str, int, int, int, int]]]
    if whole:
        groups = [[*matcher.get_opcodes()]]
    else:
        groups = matcher.get_grouped_opcodes(3)
    for n, group in enumerate(groups):
        if n > 0:
            yield DiffLine("gap")
        for tag, i1, i2, j1, j2 in group:
            if tag == "equal":
                for k, line in enumerate(a[i1:i2], 1):
                    yield DiffLine("same", [DiffPart(line)], i1 + k, j1 + k)
            else:
                yield from changed_lines(a[i1:i2], b[j1:j2], i1 + 1, j1 + 1, words)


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


def get_block_text(doc: Document, par_id: str, version: Version) -> str:
    """
    Get the text that a block had in a version, as in the text of the whole document.

    :param doc: The document.
    :param par_id: The id of the block.
    :param version: The version.
    :return: The text with the attributes.
    :raises NotExist: If the version does not have the block or its text is not saved.
    """
    par_hash = read_hashes(doc, version).get(par_id)
    if par_hash is None:
        raise NotExist("The version does not have this block.")
    if not DocParagraph.is_stored(doc, par_id, par_hash):
        raise NotExist("The text of the block has not been saved.")
    return DocumentWriter([DocParagraph.get(doc, par_id, par_hash).dict()]).get_text()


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

    :param versions: The versions from the newest to the oldest.
    :return: The groups in the same order.
    """
    groups: list[list[ListedVersion]] = []
    for v in versions:
        if groups and v.entry.is_same_save(groups[-1][-1].entry):
            groups[-1].append(v)
        else:
            groups.append([v])
    return groups


def get_neighbours(
    entries: list[ChangelogEntry], version: Version
) -> tuple[Version | None, Version | None]:
    """
    Get the versions before and after a version.

    The versions that were undone by returning to a version are skipped, unless the
    given version is one of them.

    :param entries: The changes from the newest to the oldest.
    :param version: The version.
    :return: The previous and the next version, or None for those that do not exist.
    """
    versions = [e.version for e in entries if not e.undone]
    if version not in versions:
        versions = [e.version for e in entries]
    if version not in versions:
        return None, None
    i = versions.index(version)
    return (
        versions[i + 1] if i + 1 < len(versions) else None,
        versions[i - 1] if i > 0 else None,
    )


@dataclass
class RestoreEffects:
    """What returning to a version would do to the current one."""

    added: int
    """The number of the paragraphs that would come back."""

    deleted: int
    """The number of the paragraphs that would disappear."""

    changed: int
    """The number of the paragraphs whose text would change."""

    later_changes: int
    """The number of the changes made after the version."""

    later_users: list[ChangelogEntry]
    """The newest of those changes of each user."""


def read_hashes(doc: Document, version: Version) -> dict[str, str]:
    """
    Read the paragraphs of a version.

    :param doc: The document.
    :param version: The version.
    :return: The hashes of the paragraphs by id.
    """
    lines = [line.rstrip("\n").split("/") for line in doc.get_doc_lines(version)]
    return {par_id: "/".join(par_hash) for par_id, *par_hash in lines if par_id}


def get_undoing_return(
    entries: list[ChangelogEntry], version: Version
) -> ChangelogEntry | None:
    """
    Get the return to an earlier version that undid a version.

    :param entries: The changes of the document from the newest to the oldest.
    :param version: The version.
    :return: The change that returned, or None if the version has not been undone.
    """
    undoing = None
    for e in entries:
        if e.version == version:
            return undoing if e.undone else None
        if isinstance(e.op, RestoreOperation) and not e.undone:
            undoing = e
    return None


def get_restore_effects(
    doc: Document, version: Version, entries: list[ChangelogEntry]
) -> RestoreEffects:
    """
    Find out what returning to a version would do to the current one.

    :param doc: The document.
    :param version: The version to return to.
    :param entries: The changes of the document from the newest to the oldest.
    :return: The effects.
    """

    now, then = read_hashes(doc, doc.get_version()), read_hashes(doc, version)
    later = [e for e in entries if e.version > version]
    users: dict[int, ChangelogEntry] = {}
    for e in later:
        users.setdefault(e.group_id, e)
    return RestoreEffects(
        added=len(then.keys() - now.keys()),
        deleted=len(now.keys() - then.keys()),
        changed=sum(now[i] != then[i] for i in now.keys() & then.keys()),
        later_changes=len(later),
        later_users=list(users.values()),
    )


@dataclass
class VersionPage:
    """What the page of a version shows."""

    version: Version
    current: Version
    compared: Version
    shown: ListedVersion | None
    """The change that made the version, if it is in the changelog."""

    neighbours: tuple[Version | None, Version | None]
    """The versions before and after the shown one."""

    compared_neighbours: tuple[Version | None, Version | None]
    """The versions before and after the compared one."""

    listed: list[list[ListedVersion]]
    """The versions that can be picked by save, the newest first."""

    text: str
    diff: list[DiffLine]
    """What returning from the compared version to this one would change."""

    is_same: bool
    """Whether the texts of the versions are the same."""

    undone_by: ChangelogEntry | None
    """The return to an earlier version that undid the shown one, if any."""

    effects: RestoreEffects
    """What returning to the version would do."""

    new_changes: list[ListedVersion]
    """The changes made after the version that the user has seen as the current one."""

    missing: int
    """The number of the paragraphs whose text in the version is not saved."""


def get_version_page(
    d: DocInfo,
    version: Version,
    compare: str | None,
    whole: bool = False,
    seen: str | None = None,
) -> VersionPage:
    """
    Collect what the page of a version shows.

    :param d: The document.
    :param version: The version to show.
    :param compare: The version to compare with, or None for the current one.
    :param whole: Whether to show the whole text in the differences.
    :param seen: The version that the user has seen as the current one, if any. If it
        was compared, the new current version is compared instead.
    :return: The contents of the page.
    :raises NotExist: If one of the versions does not exist.
    """
    doc = Document(d.id)
    current = doc.get_version()
    seen_version = parse_version(seen) if seen else current
    compared = parse_version(compare) if compare else current
    if compared == seen_version:
        compared = current
    entries = doc.get_changelog(-1).entries
    versions = [e.version for e in entries]
    index = versions.index(version) if version in versions else None
    visible = [e for e in entries if not e.undone]
    text, missing = get_version_text(doc, version)
    other_text, _ = get_version_text(doc, compared)
    reader = ExcerptReader(doc)
    picked = {e.version for e in visible[:MAX_LISTED_VERSIONS]} | {version, compared}
    listed = [ListedVersion(e, reader.read(e)) for e in entries if e.version in picked]
    return VersionPage(
        version=version,
        current=current,
        compared=compared,
        shown=(
            None
            if index is None
            else ListedVersion(entries[index], reader.read(entries[index]))
        ),
        neighbours=get_neighbours(entries, version),
        compared_neighbours=get_neighbours(entries, compared),
        listed=group_by_save(listed),
        text=text,
        diff=list(diff_lines(other_text, text, whole)),
        is_same=other_text == text,
        undone_by=get_undoing_return(entries, version),
        effects=get_restore_effects(doc, version, entries),
        new_changes=[
            ListedVersion(e, reader.read(e))
            for e in entries[:MAX_LISTED_VERSIONS]
            if e.version > seen_version
        ],
        missing=missing,
    )
