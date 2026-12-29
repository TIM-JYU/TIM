"""Attach the images and other files of a ZIP to TIM documents.

A file in a ZIP is an attachment when its name has an extension. The
documents of the ZIP are read from TIM after the import, with their macros
expanded as in viewing them, preambles included. A reference
``/images/<path>/name`` or ``/files/<path>/name`` whose path is a document
of the imported folder, such as ``/images/%%docpath%%/name`` or
``/images/%%kuvat%%/name`` with a macro ``kuvat`` for a path, attaches the
file of that name in the folder of that document to it. A reference does not
attach anything to the document it is in, unless it names that document,
so an image shows only to those who can view the document it is attached to.
A file that no document refers to is attached to the ``files`` document of
its folder, which gets a list item that shows or links each of its files.

An attachment whose newest upload of the same name in the document has
the same content is not uploaded again, and one content is uploaded only
once in an import: the other documents get the same upload.
"""

import hashlib
import json
import re
from dataclasses import dataclass, field
from datetime import datetime, timezone
from pathlib import Path, PurePosixPath
from typing import Any, Callable, Iterable, NamedTuple
from urllib.parse import urlparse

import commonmark  # type: ignore[import-untyped]

from timApp.document.docentry import DocEntry
from timApp.document.docinfo import DocInfo
from timApp.document.docparagraph import DocParagraph
from timApp.document.document import Document
from timApp.document.documentparser import DocumentParser
from timApp.document.translation.translation import Translation
from sqlalchemy import select
from sqlalchemy.orm import aliased

from timApp.document.viewcontext import default_view_ctx
from timApp.folder.folder import Folder
from timApp.item.block import Block, BlockType
from timApp.item.blockassociation import BlockAssociation
from timApp.item.plain_files import PLAIN_TEMPLATE_KEY, new_plain_source
from timApp.item.reference_cache import (
    FileReferences,
    find_dependencies,
    read_references,
    save_references,
    watch_filters,
)
from timApp.item.validation import validate_item
from timApp.item.zip_ids import KeptFile, valid_id
from timApp.timdb.exceptions import TimDbException
from timApp.timdb.newest import newest_first
from timApp.timdb.sqa import db, run_sql
from timApp.upload.uploadedfile import UploadedFile
from timApp.user.user import User, view_access_set
from timApp.user.usergroup import (
    UserGroup,
    get_anonymous_group_id,
    get_logged_in_group_id,
)
from timApp.util.utils import get_current_time, join_location

try:
    from flask_babel import gettext as _
except ImportError:  # pragma: no cover
    from gettext import gettext as _

# The document of a folder that gets the files no document refers to.
FILES_DOCUMENT_NAME = "files"

IMAGE_EXTENSIONS = {
    "apng",
    "avif",
    "bmp",
    "gif",
    "ico",
    "jpeg",
    "jpg",
    "png",
    "svg",
    "webp",
}

DOCPATH_REFERENCE = re.compile(r"/(?:images|files)/%%docpath%%/([\w.-]+)")
# A reference in expanded markdown: optional host, document path, file name.
REFERENCE = re.compile(
    r"(?:https?://([^/\s\"'()<>]+))?/(?:images|files)/([^\s\"'()<>?#]+)/([\w.-]+)"
    # An address that goes on is not that of a file, such as /files/a/b/.
    r"(?![\w.-]*/)"
)
# A reference to an upload by its id, as the editor makes them, also with
# the path of the document before the id.
ID_REFERENCE = re.compile(
    r"(?:https?://([^/\s\"'()<>]+))?/(?:images|files)/"
    r"(?:[^\s\"'()<>?#]+/)?(\d+)/([\w.-]+)"
)
# A reference to a file before expanding macros, for the name of the file.
FILE_REFERENCE_NAME = re.compile(r"/(?:images|files)/[^\s\"'()<>]*/([\w.-]+)")
# The start of a TIM block with attributes, which only a document has.
TIM_BLOCK = re.compile(r"^(?:#-\s*\{|(?:`{3,}|~{3,})\s*\{)", re.MULTILINE)
# The path of a translation in a ZIP; see translation_zip_path.
TRANSLATION_PATH = re.compile(r"(?P<doc>.+)\[(?P<lang>[A-Za-z0-9-]+)](?P<md>\.md)?")


# A list of the files of a push, with their SHA-1, also of those that the
# push leaves out because TIM has them already.
FILES_MANIFEST_NAME = ".tim-files.json"


def has_own_uploads(doc_id: int) -> bool:
    """Tell whether a document has uploaded files that no other document has.

    The translations of a document go to the trash with it, so they are not
    other documents, and their files count as its own. Moving such a document to the trash would break the links to its files,
    so a sync keeps it.

    :param doc_id: ID of the document.
    :return: True if an upload of the document or of its translation belongs
        to no other document.
    """
    other = aliased(BlockAssociation)
    own = {doc_id} | set(
        run_sql(select(Translation.doc_id).filter_by(src_docid=doc_id)).scalars()
    )
    return (
        run_sql(
            select(BlockAssociation.child)
            .join(Block, Block.id == BlockAssociation.child)
            .filter(
                BlockAssociation.parent.in_(own),
                Block.type_id.in_((BlockType.Image.value, BlockType.File.value)),
                ~select(other.child)
                .filter(other.child == BlockAssociation.child, other.parent.not_in(own))
                .exists(),
            )
            .limit(1)
        ).first()
        is not None
    )


class UploadIndex:
    """The newest upload of each name in documents, the documents of
    folders, and documents and folders by path, each read from the database
    once.

    Whoever attaches a file to a document calls forget for it, and whoever
    creates a document calls add_document.
    """

    def __init__(self, root_path: str | None = None) -> None:
        """Make an empty index.

        :param root_path: TIM path of the transferred folder; the documents
            under it are read in one query when the first is asked for.
        """
        self._by_block: dict[int, dict[str, UploadedFile | None]] = {}
        self._folders: dict[str, list[DocInfo]] = {}
        self._root_path = root_path
        self._documents: dict[str, DocEntry] | None = None
        self._folder_by_path: dict[str, Folder] = {}
        self._ids_in_folder: set[int] | None = None

    def in_folder(self, doc_id: int) -> bool:
        """Tell whether a document was in the transferred folder when first asked.

        :param doc_id: ID of the document or translation.
        :return: True if it was under the folder, also in its subfolders.
        """
        if self._ids_in_folder is None:
            under = DocEntry.name.startswith(f"{self._root_path}/", autoescape=True)
            originals = select(DocEntry.id).filter(under)
            self._ids_in_folder = set(run_sql(originals).scalars()) | set(
                run_sql(
                    select(Translation.doc_id).filter(
                        Translation.src_docid.in_(originals)
                    )
                ).scalars()
            )
        return doc_id in self._ids_in_folder

    def document(self, path: str) -> DocInfo | None:
        """Find a document by its TIM path, as DocEntry.find_by_path does.

        :param path: TIM path of the document or of a translation.
        :return: The document or translation, or None.
        """
        documents = self._documents
        if documents is None:
            documents = self._documents = {}
            if self._root_path:
                for entry in run_sql(
                    select(DocEntry).filter(
                        DocEntry.name.startswith(self._root_path + "/", autoescape=True)
                    )
                ).scalars():
                    documents[entry.name] = entry
        found = documents.get(path)
        return found if found is not None else DocEntry.find_by_path(path)

    def add_document(self, doc: DocEntry) -> None:
        """Remember a document created after the index was made.

        :param doc: The document.
        """
        if self._documents is not None:
            self._documents[doc.path] = doc

    def folder(self, path: str) -> Folder | None:
        """Find a folder by its TIM path.

        A folder found is remembered; a missing one is looked for again,
        as the import may make it.

        :param path: TIM path of the folder.
        :return: The folder, or None.
        """
        found = self._folder_by_path.get(path)
        if found is None:
            found = Folder.find_by_path(path)
            if found is not None:
                self._folder_by_path[path] = found
        return found

    def load(self, blocks: Iterable[Block]) -> None:
        """Read the uploads of the documents not read yet, in few queries.

        :param blocks: Blocks of the documents.
        """
        ids = list(dict.fromkeys(b.id for b in blocks if b.id not in self._by_block))
        for start in range(0, len(ids), 1000):
            chunk = ids[start : start + 1000]
            for block_id in chunk:
                self._by_block[block_id] = {}
            rows = run_sql(
                select(BlockAssociation.parent, Block)
                .join(BlockAssociation, BlockAssociation.child == Block.id)
                .filter(BlockAssociation.parent.in_(chunk))
                .order_by(*newest_first(Block.created, Block.id))
            ).all()
            for parent, child in rows:
                names = self._by_block[parent]
                if child.description is not None and child.description not in names:
                    # As UploadedFile.find_first_child: the newest child of
                    # the name, which may be no upload.
                    names[child.description] = UploadedFile.from_block(child)

    def newest(self, block: Block, name: str) -> UploadedFile | None:
        """Return the newest upload of a name in a document.

        :param block: Block of the document.
        :param name: Name of the file.
        :return: The upload, or None.
        """
        self.load([block])
        return self._by_block[block.id].get(name)

    def forget(self, block: Block) -> None:
        """Read the uploads of a document again when next asked.

        :param block: Block of the document.
        """
        self._by_block.pop(block.id, None)

    def documents_in(self, path: str) -> list[DocInfo] | None:
        """Return the documents of a folder, not of its subfolders, and
        their translations, with their uploads read.

        :param path: TIM path of the folder.
        :return: The documents, or None if there is no such folder.
        """
        if path not in self._folders:
            folder = self.folder(path)
            docs = (
                None
                if folder is None
                else folder.get_all_documents(include_subdirs=False)
            )
            if docs is None:
                return None
            docs = with_translations(docs)
            self.load(doc.block for doc in docs)
            self._folders[path] = docs
        return self._folders[path]


def with_translations(documents: Iterable[DocInfo]) -> list[DocInfo]:
    """Add the translations of documents after each document.

    :param documents: Original documents.
    :return: The documents and their translations.
    """
    result: list[DocInfo] = []
    for doc in documents:
        result.append(doc)
        result.extend(tr for tr in doc.translations if tr.id != doc.id)
    return result


class FileInfo(NamedTuple):
    """SHA-1, size and id of a file of the other side, from a files manifest."""

    sha1: str
    # None in a manifest without sizes.
    size: int | None = None
    # The id in the TIM that has the file; None if it is not told. With global
    # ids, the same file has the same id in every TIM.
    id: int | None = None


def same_content(upload: UploadedFile, info: FileInfo) -> bool:
    """Tell whether an upload has the content of a file of the other side.

    The size is compared first, because it costs no reading.

    :param upload: The upload in TIM.
    :param info: SHA-1 and size of the file.
    :return: True if the content is the same.
    """
    if info.size is not None:
        try:
            if upload.size != info.size:
                return False
        except OSError:
            return False
    return upload.sha1_digest == info.sha1


@dataclass
class Attachment:
    path: str
    data: bytes
    # For a file that the ZIP leaves out: its SHA-1 and the upload in TIM
    # that has the same content.
    known_sha1: str | None = None
    existing: Block | None = field(default=None, repr=False)
    # A large file received alone: it is on disk and is moved into TIM.
    source: Path | None = None

    @property
    def folder(self) -> str:
        parent = str(PurePosixPath(self.path).parent)
        return "" if parent == "." else parent

    @property
    def name(self) -> str:
        return PurePosixPath(self.path).name

    @property
    def block_type(self) -> BlockType:
        extension = self.name.rsplit(".", 1)[-1].lower()
        return BlockType.Image if extension in IMAGE_EXTENSIONS else BlockType.File

    @property
    def list_item(self) -> str:
        """Markdown list item for the files document."""
        stem = self.name.rsplit(".", 1)[0]
        if self.block_type == BlockType.Image:
            return f"- ![{stem}](/images/%%docpath%%/{self.name})"
        return f"- [{self.name}](/files/%%docpath%%/{self.name})"

    @property
    def sha1(self) -> str:
        if self.known_sha1 is not None:
            return self.known_sha1
        return hashlib.sha1(self.data).hexdigest()

    def content(self) -> bytes:
        """Return the content, from TIM for a file that the ZIP left out."""
        if self.existing is not None and not self.data:
            upload = UploadedFile.find_by_id(self.existing.id)
            if upload is not None:
                return upload.data
        return self.data


def decoded(data: bytes | None) -> str | None:
    """Return the text of a file, or None if it is not UTF-8 text.

    :param data: Content of the file.
    :return: The text, without a byte order mark.
    """
    if data is None:
        return None
    try:
        text = data.decode("utf-8-sig")
    except UnicodeDecodeError:
        return None
    return None if "\0" in text else text


def referred_file_names(texts: Iterable[str]) -> set[str]:
    """Return the names that texts refer to as files, before expanding macros.

    :param texts: Texts of the files of a ZIP.
    :return: Names in references such as /files/%%docpath%%/name.
    """
    return {name for text in texts for name in FILE_REFERENCE_NAME.findall(text)}


def translation_zip_path(zip_path: str, lang_id: str) -> str:
    """Return the path in a ZIP of a translation of a document.

    In TIM a translation is at <document>/<language>, but in a ZIP the
    document is a file, so the translation is <document>[<language>]
    beside it. The extension .md stays last, so that an editor knows the
    type of the file. TIM names cannot have brackets, so the name is
    unambiguous.

    :param zip_path: Path of the document in the ZIP.
    :param lang_id: Language of the translation, such as en-GB.
    :return: Such as kissat[en-GB], or kissat[en-GB].md for kissat.md.
    """
    name = zip_path.removesuffix(".md")
    return f"{name}[{lang_id}]{zip_path[len(name):]}"


def translation_parts(path: str) -> tuple[str, str] | None:
    """Tell the document and language of a translation path of a ZIP.

    :param path: Path in the ZIP, such as kissat[en-GB].md.
    :return: Such as ("kissat.md", "en-GB"), or None for other paths, also
        for kissat.md[en-GB], so that a translation has only one path.
    """
    match = TRANSLATION_PATH.fullmatch(path)
    if match is None:
        return None
    document, language = match["doc"] + (match["md"] or ""), match["lang"]
    is_same = translation_zip_path(document, language) == path
    return (document, language) if is_same else None


def tim_item_path(root_path: str, path: str) -> str:
    """Return the TIM path of an item of a ZIP.

    :param root_path: TIM path of the imported folder.
    :param path: Path in the ZIP; kissat[en-GB] is the translation
        kissat/en-GB.
    :return: The TIM path.
    """
    parts = translation_parts(path)
    if parts is None:
        return join_location(root_path, path)
    return f"{join_location(root_path, parts[0])}/{parts[1]}"


def is_attachment(
    path: str,
    data: bytes,
    metadata: dict[str, dict[str, Any]],
    referred: set[str],
    known: set[str] | None = None,
) -> bool:
    """Tell whether a file of a ZIP is an attachment rather than a document.

    Many documents have a dot in the name, such as lib.js for a plugin or
    luento.tex, so the content decides more than the extension. In order:
    the metadata; binary content is an attachment, also with a name
    without a dot, because an upload may have such a name; text with a name
    without a dot is a document; text with TIM blocks, such as a settings block, is a
    document; a file that was an attachment at the export stays one; the
    extension of a binary image is an attachment; text that another file
    refers to as /files/.../name or /images/.../name is an attachment; a .md
    file is a document. Other text, also an SVG image, is a pure text
    document (see plain_files), or an attachment if it is too large for one or
    TIM could not keep it exactly as it is.

    :param path: Path of the file in the ZIP.
    :param data: Content of the file.
    :param metadata: ZIP metadata by path.
    :param referred: Names that the files of the ZIP refer to as files.
    :param known: Paths of the attachments that the ZIP metadata lists.
    :return: True if the file is an attachment.
    """
    meta_type = metadata.get(path, {}).get("type")
    if meta_type is not None:
        return meta_type != "document"
    text = decoded(data)
    if text is None:
        return True
    name = path.rsplit("/", 1)[-1]
    if "." not in name or translation_parts(path):
        return False
    if TIM_BLOCK.search(text):
        return False
    if known and path in known:
        return True
    extension = name.rsplit(".", 1)[-1].lower()
    if extension in IMAGE_EXTENSIONS and extension != "svg":
        return True
    if name in referred:
        return True
    return extension != "md" and new_plain_source(name, data) is None


def is_plain_file(path: str, data: bytes, metadata: dict[str, dict[str, Any]]) -> bool:
    """Tell whether a document of a ZIP is only the content of a text file.

    :param path: Path of the file in the ZIP.
    :param data: Content of a file for which is_attachment is False.
    :param metadata: ZIP metadata by path.
    :return: True for a pure text document (see plain_files), False for the
        source of an ordinary document.
    """
    meta = metadata.get(path)
    if meta is not None:
        return isinstance(meta.get(PLAIN_TEMPLATE_KEY), str)
    name = path.rsplit("/", 1)[-1]
    text = decoded(data)
    return (
        text is not None
        and "." in name
        and translation_parts(path) is None
        and not name.lower().endswith(".md")
        and TIM_BLOCK.search(text) is None
    )


def with_macros(content: str) -> str:
    """Return the text of the blocks that do not have nomacros="true".

    In those blocks %%docpath%% is text, such as in an example.

    :param content: Markdown of the document.
    :return: Markdown of the other blocks.
    """
    return "\n".join(
        str(block.get("md") or "")
        for block in DocumentParser(content).get_blocks()
        if str((block.get("attrs") or {}).get("nomacros")).lower() != "true"
    )


def referred_names(content: str) -> set[str]:
    """Return the file names a document refers to with %%docpath%%.

    :param content: Markdown of the document.
    :return: Names in ``/images/%%docpath%%/name`` and
        ``/files/%%docpath%%/name``, not in blocks with nomacros="true".
    """
    return set(DOCPATH_REFERENCE.findall(with_macros(content)))


def document_references(
    found: Iterable[tuple[str, str, str]], root_path: str, host: str
) -> set[tuple[str, str]]:
    """Find the references to documents of a folder among references by path.

    :param found: Host, path and file name of the references, as REFERENCE
        finds them in markdown with macros expanded.
    :param root_path: TIM path of the folder.
    :param host: Host name of this TIM; a reference with another host is
        not to this TIM.
    :return: Pairs of document path relative to the folder and file name.
    """
    prefix = f"{root_path}/" if root_path else ""
    result: set[tuple[str, str]] = set()
    for ref_host, path, name in found:
        if ref_host and ref_host != host:
            continue
        path = path.strip("/")
        # /images/<document>/<id>/name refers to an upload by its id.
        if path.rsplit("/", 1)[-1].isdigit():
            continue
        if path.startswith(prefix) and len(path) > len(prefix):
            result.add((path[len(prefix) :], name))
    return result


def without_code(markdown: str) -> str:
    """Return the markdown without its code blocks and inline code.

    A reference in code, such as ``![](/images/%%docpath%%/a.png)`` in an
    example, is not a reference to a file. The links and images keep
    their addresses, and text and HTML stay as they are.

    :param markdown: Markdown of a block that is not YAML.
    :return: The text of the block outside code, one piece on each line.
    """
    pieces: list[str] = []
    walker = commonmark.Parser().parse(markdown).walker()
    while (event := walker.nxt()) is not None:
        node, entering = event["node"], event["entering"]
        if not entering or node.t in ("code", "code_block"):
            continue
        if node.t in ("link", "image") and node.destination:
            pieces.append(node.destination)
        elif node.t in ("text", "html_inline", "html_block") and node.literal:
            pieces.append(node.literal)
    return "\n".join(pieces)


def is_yaml_block(par: DocParagraph) -> bool:
    """Tell whether a block is a plugin or settings, also as a translation.

    A translated block has no plugin attribute of its own: it gets it from
    the block of the original that it refers to.

    :param par: The block.
    :return: True if the text of the block is YAML.
    """
    if par.is_yaml() or not par.is_translation():
        return par.is_yaml()
    try:
        return any(source.is_yaml() for source in par.get_referenced_pars())
    except TimDbException:
        # The block of the original is deleted.
        return False


def file_references(
    doc: DocInfo,
    wanted: Callable[[str], bool],
    preambles: dict[tuple[str, str, str | None], list[DocInfo]] | None = None,
) -> FileReferences:
    """Find the references to files in the wanted blocks of a document.

    Macros are expanded as in viewing the document, with its preambles
    but without a user; blocks with nomacros keep their text. Code in
    blocks other than plugins and settings is left out.

    :param doc: The document.
    :param wanted: Tells from the markdown of a block whether to expand it;
        expanding every block of many documents would be slow.
    :param preambles: Preamble documents by DocInfo.preamble_key, found for
        the documents before; this document's are added. The documents of
        a folder share them, so they are found and read once.
    :return: The references; those of may_refer_to_file are remembered, see
        reference_cache.
    """
    if preambles is not None:
        key = doc.preamble_key()
        if key is not None and key in preambles:
            doc.use_preamble_docs(preambles[key])
        elif key is not None:
            preambles[key] = doc.get_preamble_docs()
    # A new Document, so that nothing cached before the import is used.
    document = Document(doc.id)
    document.docinfo = doc
    pars = [
        (par, is_yaml_block(par))
        for par in document.get_paragraphs()
        if wanted(par.get_markdown())
    ]
    if not pars:
        return FileReferences([], [])
    settings = document.get_settings()
    macroinfo = settings.get_macroinfo(default_view_ctx)
    dependencies = (
        find_dependencies(pars, settings, macroinfo)
        if wanted is may_refer_to_file
        else None
    )
    remembered = (
        read_references(doc.id, dependencies.key) if dependencies is not None else {}
    )
    asked_outside = watch_filters(macroinfo)
    result = FileReferences([], [])
    to_save: dict[str, FileReferences] = {}
    for par, is_yaml in pars:
        found = remembered.get(par.get_id())
        if found is None:
            text = par.get_expanded_markdown(macroinfo, ignore_errors=True)
            if not is_yaml:
                text = without_code(text)
            found = FileReferences(REFERENCE.findall(text), ID_REFERENCE.findall(text))
            if (
                dependencies is not None
                and not asked_outside()
                and par.get_id() not in dependencies.changing
            ):
                to_save[par.get_id()] = found
        result.by_path.extend(found.by_path)
        result.by_id.extend(found.by_id)
    if dependencies is not None and to_save:
        save_references(doc.id, dependencies.key, {**remembered, **to_save})
    return result


def may_refer_to_file(markdown: str) -> bool:
    """Tell whether a block may refer to a file, so it is worth expanding.

    :param markdown: Markdown of the block.
    :return: True if it has a file path or a macro.
    """
    return "/images/" in markdown or "/files/" in markdown or "%%" in markdown


def files_added_since(
    root_path: str,
    since: datetime,
    exclude_re: re.Pattern[str] | None,
    user: User,
) -> list[dict[str, str]]:
    """List the files attached to the documents of a folder after a time.

    A sync without the files (tim_sync --fast) tells with these what it
    did not bring. Only the documents that the user can view and that the
    pattern does not exclude are looked at; the files are not read.

    :param root_path: TIM path of the folder.
    :param since: When the importing side last got the files.
    :param exclude_re: The exclusion pattern of the sync, or None.
    :param user: The user who synchronizes.
    :return: {path, document}, both relative to the folder: the file as
        it would be in the folder of its document, and the document.
    """
    prefix = root_path + "/"
    rows = run_sql(
        select(DocEntry, Block.description)
        .join(BlockAssociation, BlockAssociation.parent == DocEntry.id)
        .join(Block, BlockAssociation.child == Block.id)
        .filter(DocEntry.name.startswith(prefix, autoescape=True))
        .filter(Block.type_id.in_((BlockType.File.value, BlockType.Image.value)))
        .filter(Block.created > since)
        .order_by(DocEntry.name, Block.description)
    ).all()
    found: list[dict[str, str]] = []
    for doc, name in rows:
        if not name or (exclude_re is not None and exclude_re.search(doc.name)):
            continue
        if not user.has_view_access(doc):
            continue
        document = doc.name[len(prefix) :]
        folder = str(PurePosixPath(document).parent).lstrip(".")
        item = {
            "path": join_location(folder, name) if folder else name,
            "document": document,
        }
        if item not in found:
            found.append(item)
    return found


def this_host() -> str:
    """Return the host name of this TIM, as in references to it."""
    from timApp.tim_app import app

    return urlparse(app.config["TIM_HOST"]).netloc


def attachment_documents(
    attachments: list[Attachment],
    references: Iterable[tuple[str, str]],
    documents: set[str],
    left_out: Callable[[str], bool] | None = None,
) -> dict[str, list[str]]:
    """Tell which documents each attachment goes to.

    :param attachments: Attachments of the ZIP.
    :param references: Pairs of document path and file name that the
        documents refer to, relative to the imported folder.
    :param documents: Paths of the ZIP documents; a reference to another
        document is used only if it is a files document or left_out.
    :param left_out: Tells whether a document that the ZIP lacks was left
        out on purpose but is in TIM, as tim_sync leaves out the documents
        not worked on; its files go to it as usual.
    :return: Paths of the target documents by attachment path.
    """
    referred: dict[tuple[str, str], set[str]] = {}
    for doc_path, name in references:
        parsed = PurePosixPath(doc_path)
        if (
            doc_path not in documents
            and parsed.name != FILES_DOCUMENT_NAME
            and not (left_out is not None and left_out(doc_path))
        ):
            continue
        folder = str(parsed.parent).lstrip(".")
        referred.setdefault((folder, name), set()).add(doc_path)
    result: dict[str, list[str]] = {}
    for attachment in attachments:
        targets = sorted(referred.get((attachment.folder, attachment.name), set()))
        if not targets:
            targets = [
                (
                    join_location(attachment.folder, FILES_DOCUMENT_NAME)
                    if attachment.folder
                    else FILES_DOCUMENT_NAME
                )
            ]
        result[attachment.path] = targets
    return result


def zip_references(
    root_path: str,
    documents: set[str],
    names: set[str],
    changed: set[str],
    index: UploadIndex | None = None,
    by_id: dict[str, set[tuple[int, str]]] | None = None,
) -> dict[str, set[tuple[str, str]]]:
    """Find what the imported documents refer to, as they are in TIM.

    Only blocks that may refer to a file are expanded: in every document
    the blocks that mention the name of a ZIP file, and in the changed
    documents also the blocks with a file path or a macro.

    :param root_path: TIM path of the imported folder.
    :param documents: Paths of the ZIP documents relative to the folder.
    :param names: Names of the ZIP files.
    :param changed: Paths of the documents that the import created or
        changed; their references to missing files are reported.
    :param index: Documents read before; without it, they are read now.
    :param by_id: If given, gets the id and name of the files that the changed
        documents refer to by id, by the path of the document.
    :return: Pairs of document path relative to the folder and file name
        by the path of the document that refers to them.
    """
    host = this_host()

    def mentions_name(markdown: str) -> bool:
        return any(name in markdown for name in names)

    def may_refer(markdown: str) -> bool:
        return may_refer_to_file(markdown) or mentions_name(markdown)

    index = index or UploadIndex(root_path)
    result: dict[str, set[tuple[str, str]]] = {}
    preambles: dict[tuple[str, str, str | None], list[DocInfo]] = {}
    for path in sorted(documents):
        wanted = may_refer if path in changed else mentions_name
        if not names and wanted is mentions_name:
            continue
        doc = index.document(tim_item_path(root_path, path))
        if doc is not None:
            found = file_references(doc, wanted, preambles)
            result[path] = document_references(found.by_path, root_path, host)
            if by_id is not None and path in changed:
                by_id[path] = {
                    (int(file_id), name)
                    for ref_host, file_id, name in found.by_id
                    if not ref_host or ref_host == host
                }
    return result


def missing_ids(
    by_id: dict[str, set[tuple[int, str]]], told: set[int]
) -> list[dict[str, str]]:
    """Find the files that documents refer to by an id that is not here.

    :param by_id: The id and name of the files by the referring document.
    :param told: Ids of the files that the ZIP metadata lists: they are in
        the ZIP, or the import tells why they are not.
    :return: {document, path, reason} for each missing file, path as
        <id>/<name>.
    """
    ids = {file_id for files in by_id.values() for file_id, _name in files} - told
    here = set(run_sql(select(Block.id).filter(Block.id.in_(ids))).scalars())
    reason = _("There is no file with this id here, and the transfer did not have it.")
    return [
        {"document": doc_path, "path": f"{file_id}/{name}", "reason": reason}
        for doc_path, files in sorted(by_id.items())
        for file_id, name in sorted(files)
        if file_id in ids and file_id not in here
    ]


def missing_files(
    root_path: str,
    references: dict[str, set[tuple[str, str]]],
    changed: set[str],
    attachments: list[Attachment],
    index: UploadIndex | None = None,
    told: set[str] | None = None,
) -> list[dict[str, str]]:
    """Find the files that changed documents refer to but that are nowhere.

    A file is missing if the ZIP does not have it in the folder of the
    document referred to and that document in TIM has no file of the name.
    A reference to a document or a folder, such as a macro for the start of
    addresses, is not a reference to a file.

    :param root_path: TIM path of the imported folder.
    :param references: References by the path of the referring document.
    :param changed: Paths of the documents created or changed by the import.
    :param attachments: Attachments of the ZIP.
    :param index: Uploads read before; without it, they are read now.
    :param told: Paths of the files that the import tells about otherwise,
        such as those left out for their size.
    :return: {document, path, reason} for each missing file, path relative to
        the folder as the file would be in the ZIP.
    """
    index = index or UploadIndex(root_path)
    in_zip = {attachment.path for attachment in attachments} | (told or set())
    missing: list[dict[str, str]] = []
    for doc_path in sorted(changed & references.keys()):
        for target, name in sorted(references[doc_path]):
            folder = str(PurePosixPath(target).parent).lstrip(".")
            path = join_location(folder, name) if folder else name
            if path in in_zip:
                continue
            doc = index.document(join_location(root_path, target))
            if doc is not None and index.newest(doc.block, name):
                continue
            item_path = join_location(root_path, f"{target}/{name}")
            if index.document(item_path) or index.folder(item_path):
                continue
            if doc is None:
                reason = _("There is no document %(document)s.") % {"document": target}
            else:
                reason = _("The document %(document)s has no file of this name.") % {
                    "document": target
                }
            missing.append({"document": doc_path, "path": path, "reason": reason})
    return missing


def skipped_document_files(
    left: list[tuple[int | str, str, str]], placed: set[int | str]
) -> list[dict[str, str]]:
    """Tell which files are left out because their document was skipped.

    A file that some other document got is not told: nothing is missing.

    :param left: The id of the file, or its path without one, its document
        that was skipped, and its path in the ZIP.
    :param placed: The ids or paths of the files that some document has.
    :return: {path, document, reason} for each file and document once.
    """
    reason = _("The document of the file was skipped.")
    first: dict[tuple[int | str, str], str] = {}
    for file, document, path in left:
        if file not in placed:
            first.setdefault((file, document), path)
    return [
        {"path": path, "document": document, "reason": reason}
        for (_file, document), path in first.items()
    ]


def changed_id_file_reason() -> str:
    """Tell why a changed file that documents refer to by its id is skipped.

    :return: The reason, in the language of the user.
    """
    return _(
        "The file has changed, but documents refer to it by its id, "
        "which always gives the old file. Give the file a new name "
        "and refer to it as /images/%%docpath%%/name."
    )


def attach_files(
    root_path: str,
    attachments: list[Attachment],
    documents: set[str],
    imported: set[str],
    changed: set[str],
    user: User,
    owner: UserGroup,
    left_out: set[tuple[str, str]] | None = None,
    index: UploadIndex | None = None,
    exclude_re: re.Pattern[str] | None = None,
    kept: dict[str, KeptFile] | None = None,
    told_ids: set[int] | None = None,
    told_paths: set[str] | None = None,
) -> dict[str, Any]:
    """Attach the files of a ZIP to TIM documents.

    The caller commits.

    :param root_path: TIM path of the folder the ZIP is imported to.
    :param attachments: Attachments of the ZIP.
    :param documents: Paths of the ZIP documents; their references are
        read from TIM after the import.
    :param imported: Paths of the ZIP documents that were imported; files
        of a skipped document are skipped too.
    :param changed: Paths of the ZIP documents that the import created or
        changed; their references to missing files are reported.
    :param user: The importing user.
    :param owner: Owner of new documents and uploads.
    :param left_out: (file path, document path) pairs not to attach: the
        source left out the document's own file of that path.
    :param index: Uploads read before, as by find_known_upload; without
        it, they are read now.
    :param exclude_re: The exclusion pattern of the ZIP: a file that a
        document refers to in a document that the pattern left out goes to
        that document.
    :param kept: Files that keep their ids, by path in the ZIP: such a file
        gets its id and belongs to its documents, whatever refers to it.
    :param told_ids: If the ids of the ZIP are kept, the ids of the files that
        its metadata lists; a reference to another id that is not here is
        reported as missing.
    :param told_paths: Paths of the files that the ZIP metadata tells to be
        left out; they are not reported as missing.
    :return: attached and unchanged as lists of {path, document}, skipped
        as a list of {path, reason} and maybe the document, missing as a list
        of {document, path, reason} of files that changed documents refer to
        but that are nowhere, and documents as the paths of the documents that
        got files, which an import must not delete, and ids as the id here of
        each file of the ZIP that is in a document.
    """
    index = index or UploadIndex(root_path)
    attached: list[dict[str, str]] = []
    unchanged: list[dict[str, str]] = []
    skipped: list[dict[str, str]] = []
    used_documents: set[str] = set()
    uploads: dict[tuple[str, str], Block] = {}
    file_ids: dict[str, int] = {}
    if kept:
        attachments = _attach_kept_files(
            root_path,
            attachments,
            kept,
            documents,
            imported,
            user,
            owner,
            index,
            {"attached": attached, "unchanged": unchanged, "skipped": skipped},
            used_documents,
            file_ids,
        )
    by_id: dict[str, set[tuple[int, str]]] = {}
    by_document = zip_references(
        root_path, documents, {a.name for a in attachments}, changed, index, by_id
    )
    references = set().union(*by_document.values())

    known = index

    def excluded_in_tim(path: str) -> bool:
        """Tell whether the ZIP left a document of TIM out on purpose.

        :param path: Path of the document relative to the folder.
        :return: True if the exclusion pattern matches it and it exists.
        """
        full_path = join_location(root_path, path)
        return (
            exclude_re is not None
            and exclude_re.search(full_path) is not None
            and known.document(full_path) is not None
        )

    targets = attachment_documents(attachments, references, documents, excluded_in_tim)
    left: list[tuple[int | str, str, str]] = []
    for attachment in attachments:
        sha1 = attachment.sha1
        for doc_path in targets[attachment.path]:
            if left_out and (attachment.path, doc_path) in left_out:
                continue
            if doc_path in documents and doc_path not in imported:
                left.append((attachment.path, doc_path, attachment.path))
                continue
            target = join_location(root_path, doc_path)
            doc = index.document(target)
            if doc is None:
                parent = target.rsplit("/", 1)[0]
                folder = Folder.find_by_path(parent)
                if folder is None or not user.can_write_to_folder(folder):
                    skipped.append(
                        {
                            "path": attachment.path,
                            "reason": _("Missing edit access to parent folder."),
                        }
                    )
                    continue
                validate_item(target, BlockType.Document)
                doc = DocEntry.create(target, owner, title=FILES_DOCUMENT_NAME)
                db.session.flush()
                index.add_document(doc)
            elif not user.has_edit_access(doc):
                skipped.append(
                    {
                        "path": attachment.path,
                        "reason": _("Missing edit access to document."),
                    }
                )
                continue
            used_documents.add(doc_path)
            if PurePosixPath(
                doc_path
            ).name == FILES_DOCUMENT_NAME and attachment.name not in referred_names(
                doc.document.export_markdown()
            ):
                doc.document.add_paragraph(attachment.list_item)
            result = {"path": attachment.path, "document": doc_path}
            key = (attachment.name, sha1)
            newest = index.newest(doc.block, attachment.name)
            if newest is not None and newest.sha1_digest == sha1:
                uploads.setdefault(key, newest.block)
                file_ids.setdefault(attachment.path, newest.block.id)
                unchanged.append(result)
                continue
            block = uploads.get(key)
            if block is None and attachment.existing is not None:
                block = attachment.existing
            # An older upload of the document cannot be linked again.
            if block is None or block in doc.block.children:
                if attachment.source is not None and attachment.source.is_file():
                    upload = UploadedFile.save_new(
                        attachment.name,
                        attachment.block_type,
                        original_file=attachment.source,
                    )
                    # The source is moved; a second copy is read from TIM.
                    attachment.existing = upload.block
                else:
                    upload = UploadedFile.save_new(
                        attachment.name,
                        attachment.block_type,
                        file_data=attachment.content(),
                    )
                upload.block.set_owner(owner)
                block = upload.block
                uploads[key] = block
            doc.block.children.append(block)
            index.forget(doc.block)
            file_ids.setdefault(attachment.path, block.id)
            attached.append(result)
    skipped.extend(skipped_document_files(left, set(file_ids)))
    return {
        "attached": attached,
        "unchanged": unchanged,
        "skipped": skipped,
        "missing": missing_files(
            root_path, by_document, changed, attachments, index, told_paths
        )
        + (missing_ids(by_id, told_ids) if told_ids is not None else []),
        "documents": used_documents,
        "ids": file_ids,
    }


def file_counts(files: dict[str, Any]) -> dict[str, int]:
    """Count the files of an import, each once.

    The lists of the result have a file once for each of its paths in the ZIP
    and documents, which are many when documents share files.

    :param files: The result of attach_files.
    :return: all, the files in the documents, and attached, those of them that
        some document got.
    """
    ids = files["ids"]
    attached = {item["path"] for item in files["attached"]}
    return {
        "all": len(set(ids.values())),
        "attached": len({ids[path] for path in attached if path in ids}),
    }


def _attach_kept_files(
    root_path: str,
    attachments: list[Attachment],
    kept: dict[str, KeptFile],
    documents: set[str],
    imported: set[str],
    user: User,
    owner: UserGroup,
    index: UploadIndex,
    results: dict[str, list[dict[str, str]]],
    used_documents: set[str],
    file_ids: dict[str, int],
) -> list[Attachment]:
    """Attach the files that keep their ids to the documents they belong to.

    A file whose id is here already, as from an earlier transfer, is the same
    file: it is not saved again. Two paths of the ZIP with the same id, such
    as x/a.png and x/<id>_a.png, are one file.

    :param root_path: TIM path of the folder the ZIP is imported to.
    :param attachments: Attachments of the ZIP.
    :param kept: The files that keep their ids, by path in the ZIP.
    :param documents: Paths of the ZIP documents.
    :param imported: Paths of the ZIP documents that were imported.
    :param user: The importing user.
    :param owner: Owner of new uploads.
    :param index: Uploads and documents read before.
    :param results: Gets {path, document} in its lists attached and unchanged,
        and {path, reason} in skipped, with the document if it was skipped.
    :param used_documents: Gets the paths of the documents that got files.
    :param file_ids: Gets the id of each file by path in the ZIP.
    :return: The attachments that do not keep their ids, to be attached by name.
    """
    rest: list[Attachment] = []
    blocks: dict[int, Block | None] = {}
    left: list[tuple[int | str, str, str]] = []
    placed: set[int | str] = set()
    for attachment in attachments:
        file = kept.get(attachment.path)
        if file is None:
            rest.append(attachment)
            continue
        if file.id not in blocks:
            blocks[file.id] = _kept_file_block(attachment, file, owner, results)
        block = blocks[file.id]
        if block is None:
            continue
        file_ids[attachment.path] = block.id
        for doc_path in file.documents:
            result = {"path": attachment.path, "document": doc_path}
            if doc_path in documents and doc_path not in imported:
                left.append((file.id, doc_path, attachment.path))
                continue
            doc = index.document(tim_item_path(root_path, doc_path))
            if doc is None:
                continue
            if not user.has_edit_access(doc):
                results["skipped"].append(
                    {
                        "path": attachment.path,
                        "reason": _("Missing edit access to document."),
                    }
                )
                continue
            used_documents.add(doc_path)
            placed.add(file.id)
            if block in doc.block.children:
                results["unchanged"].append(result)
                continue
            doc.block.children.append(block)
            index.forget(doc.block)
            results["attached"].append(result)
    results["skipped"].extend(skipped_document_files(left, placed))
    return rest


def _kept_file_block(
    attachment: Attachment,
    file: KeptFile,
    owner: UserGroup,
    results: dict[str, list[dict[str, str]]],
) -> Block | None:
    """Find the file of an id here, or save it with that id.

    :param attachment: The file of the ZIP.
    :param file: Its id and documents.
    :param owner: Owner of a new upload.
    :param results: Gets {path, reason} in skipped if the id is not a file here.
    :return: The block of the file, or None if the id is something else here.
    """
    block = None if file.is_copy else db.session.get(Block, file.id)
    if block is not None:
        if block.type_id in (BlockType.Image.value, BlockType.File.value):
            upload = UploadedFile.find_by_id(block.id)
            if upload is not None and upload.sha1_digest != attachment.sha1:
                results["skipped"].append(
                    {"path": attachment.path, "reason": changed_id_file_reason()}
                )
                return None
            return block
        results["skipped"].append(
            {
                "path": attachment.path,
                "reason": _("The id of the file is something else here."),
            }
        )
        return None
    # The export adds the id if another file has the name in the folder.
    name = attachment.name.removeprefix(f"{file.id}_")
    block_id = None if file.is_copy else file.id
    if attachment.source is not None and attachment.source.is_file():
        upload = UploadedFile.save_new(
            name,
            attachment.block_type,
            original_file=attachment.source,
            block_id=block_id,
        )
    else:
        upload = UploadedFile.save_new(
            name,
            attachment.block_type,
            file_data=attachment.content(),
            block_id=block_id,
        )
    upload.block.set_owner(owner)
    if file.created is not None:
        # The same file as in the other TIM, so created then.
        upload.block.created = file.created
    return upload.block


def is_shown_to_all(upload: UploadedFile) -> bool:
    """Tell whether everyone may see a file, with or without logging in.

    A file shows to those who can view it or a document that it belongs to.

    :param upload: The file.
    :return: True if anonymous or logged-in users may view it now.
    """
    groups = (get_anonymous_group_id(), get_logged_in_group_id())
    now = get_current_time()
    latest = datetime.max.replace(tzinfo=timezone.utc)
    return any(
        access.usergroup_id in groups
        and access.type in view_access_set
        and (access.accessible_from or latest) <= now < (access.accessible_to or latest)
        for block in (upload.block, *upload.block.parents)
        for access in block.accesses.values()
    )


def files_to_export(
    root_path: str,
    documents: dict[str, DocInfo],
    local: dict[str, FileInfo] | None = None,
    conflicts: list[dict[str, str]] | None = None,
    known: dict[str, FileInfo] | None = None,
    unavailable: list[dict[str, Any]] | None = None,
    outside: dict[int, set[str]] | None = None,
    not_shown: list[dict[str, Any]] | None = None,
    items: Iterable[str] = (),
) -> dict[str, UploadedFile]:
    """Find the files of exported documents that the documents refer to.

    A file referred to by the path of an exported document goes to the
    folder of that document with its name, or as <id>_<name> if a document or
    a folder has that path. A file referred to by its id
    goes to the folder of the exported document it belongs to, as
    <id>_<name> if another file has the name there. One that belongs to no
    exported document goes to the first document that refers to it, but only
    if everyone may see it: in the other TIM, it shows to all who can view
    that document, and anyone who can edit the document could have written the
    id of a file that they may not see. The ZIP metadata lists the ids.

    :param root_path: TIM path of the exported folder.
    :param documents: Exported documents by path relative to the folder.
    :param local: Files that the importing side has, by path; a file with
        the same content there is left out.
    :param conflicts: If given, gets {path, document} for each document
        whose own file of a name is left out because another document of
        the folder has a different file of that name.
    :param known: If given, gets the files left out because of local.
    :param unavailable: If given, gets {path, id, document} for each file
        that TIM has but whose content is missing from its disk; such a file
        is left out instead of failing the export.
    :param outside: If given, gets the documents that refer to each file that
        belongs to none of the exported documents, by the id of the file.
    :param not_shown: If given, gets {path, id, document} for each such file
        that is left out because everyone may not see it.
    :param items: The paths of the documents and folders in the ZIP.
    :return: The files by their path in the ZIP; the first reference wins
        when two files would get the same path.
    """
    missing_ids: set[int] = set()

    def readable(file: UploadedFile, path_in_zip: str, document: str) -> bool:
        """Tell whether the content of a file is on disk, and note it if not.

        :param file: The file.
        :param path_in_zip: Its path in the ZIP.
        :param document: Path of the exported document it belongs to.
        :return: True if the file can be read.
        """
        if file.filesystem_path.is_file():
            return True
        if unavailable is not None and file.id not in missing_ids:
            missing_ids.add(file.id)
            unavailable.append(
                {"path": path_in_zip, "id": file.id, "document": document}
            )
        return False

    host = this_host()
    outside = {} if outside is None else outside
    shown: dict[int, bool] = {}
    by_id_reference: list[tuple[str, UploadedFile, str]] = []
    by_id = {doc.id: path for path, doc in documents.items()}
    index = UploadIndex()
    index.load(doc.block for doc in documents.values())
    result: dict[str, UploadedFile] = {}
    # Names that differ only in case are the same file in Windows.
    item_paths = {path.lower() for path in items}
    preambles: dict[tuple[str, str, str | None], list[DocInfo]] = {}
    for path, doc in sorted(documents.items()):
        found = file_references(doc, may_refer_to_file, preambles)
        for target, name in sorted(document_references(found.by_path, root_path, host)):
            target_doc = documents.get(target)
            if target_doc is None:
                continue
            upload = index.newest(target_doc.block, name)
            if upload is None:
                continue
            folder = str(PurePosixPath(target).parent).lstrip(".")
            zip_path = join_location(folder, name) if folder else name
            if zip_path.lower() in item_paths:
                zip_path = join_location(folder, f"{upload.id}_{name}")
            if not readable(upload, zip_path, target):
                continue
            kept = result.setdefault(zip_path, upload)
            conflict = {"path": zip_path, "document": target}
            if (
                conflicts is not None
                and kept.id != upload.id
                and conflict not in conflicts
                and (kept.size != upload.size or kept.sha1_digest != upload.sha1_digest)
            ):
                conflicts.append(conflict)
        for ref_host, block_id, name in found.by_id:
            if ref_host and ref_host != host:
                continue
            upload = UploadedFile.find_by_id(int(block_id))
            if upload is None or upload.filename != name:
                continue
            owners = sorted(by_id[p.id] for p in upload.block.parents if p.id in by_id)
            if not owners:
                if upload.id not in shown:
                    shown[upload.id] = is_shown_to_all(upload)
                if not shown[upload.id]:
                    note = {
                        "path": f"{upload.id}/{name}",
                        "id": upload.id,
                        "document": path,
                    }
                    if not_shown is not None and note not in not_shown:
                        not_shown.append(note)
                    continue
                referring = outside.setdefault(upload.id, set())
                referring.add(path)
                owners = sorted(referring)
            if len(outside.get(upload.id, ())) > 1:
                # One path, whatever the number of documents that refer to it.
                continue
            owner = path if path in owners else owners[0]
            by_id_reference.append((owner, upload, name))
    # After the files referred to by path, which keep their names.
    path_of = {path.lower(): path for path in result}
    for owner, upload, name in by_id_reference:
        folder = str(PurePosixPath(owner).parent).lstrip(".")
        zip_path = join_location(folder, name) if folder else name
        taken = path_of.get(zip_path.lower())
        if zip_path.lower() in item_paths or (
            taken is not None and result[taken].id != upload.id
        ):
            name = f"{upload.id}_{name}"
            zip_path = join_location(folder, name) if folder else name
        if readable(upload, zip_path, owner):
            result.setdefault(zip_path, upload)
            path_of.setdefault(zip_path.lower(), zip_path)
    if local:
        for path, upload in list(result.items()):
            info = local.get(path)
            if info is not None and same_content(upload, info):
                del result[path]
                if known is not None:
                    known[path] = info
    return result


def folder_files(root_path: str, documents: Iterable[DocInfo]) -> dict[str, FileInfo]:
    """List the files of the documents of a folder for a files manifest.

    The files are those that find_known_upload finds: the newest upload of
    each name in each document. If documents of one folder have different
    files of one name, the first document in path order wins, as in an
    export. The other uploads are listed as <id>_<name>, as an export names
    them, so that a file that documents refer to by its id is known too.

    :param root_path: TIM path of the folder.
    :param documents: Documents under the folder, also translations, whose
        files are in the folder of the original.
    :return: SHA-1, size and id by path relative to the folder.
    """
    prefix = f"{root_path}/"
    others: dict[int, tuple[str, UploadedFile]] = {}
    newest: dict[str, UploadedFile] = {}
    for doc in sorted(documents, key=lambda d: d.path):
        path = PurePosixPath(doc.path.removeprefix(prefix))
        if isinstance(doc, Translation):
            # kissat/en-GB is the translation of kissat.
            path = path.parent
        folder = str(path.parent).lstrip(".")
        of_document: dict[str, UploadedFile] = {}
        # The newest first.
        for upload in UploadedFile.find_all_children(doc.block):
            if upload.block.type_id in (BlockType.Image.value, BlockType.File.value):
                of_document.setdefault(upload.filename, upload)
                others.setdefault(upload.id, (folder, upload))
        for name, upload in of_document.items():
            file_path = join_location(folder, name) if folder else name
            if _safe_relative_path(file_path):
                newest.setdefault(file_path, upload)
    listed = {upload.id for upload in newest.values()}
    for file_id, (folder, upload) in others.items():
        name = f"{file_id}_{upload.filename}"
        file_path = join_location(folder, name) if folder else name
        if file_id not in listed and _safe_relative_path(file_path):
            newest.setdefault(file_path, upload)
    return {
        path: FileInfo(upload.sha1_digest, upload.size, upload.id)
        for path, upload in newest.items()
        if upload.filesystem_path.is_file()
    }


def files_manifest_json(files: dict[str, FileInfo]) -> str:
    """Return a files manifest as JSON, as read_files_manifest reads it.

    :param files: SHA-1, size and id by path.
    :return: The JSON text: a list of {path, sha1, size, id}.
    """
    return json.dumps(
        [
            {"path": path, "sha1": info.sha1, "size": info.size, "id": info.id}
            for path, info in sorted(files.items())
        ]
    )


def find_known_upload(
    root_path: str,
    path: str,
    info: FileInfo,
    user: User,
    index: UploadIndex | None = None,
) -> Block | None:
    """Find an upload in TIM that a pushed file need not be sent for.

    It is the newest upload of the name in a document of the file's folder,
    or the upload of the same id in any document of the folder pushed to, as
    many uploads can have the same name. It has the same content and is in a
    document that the user can view. An upload that is only outside the folder
    does not count: a copy in the same TIM must not share it.

    :param root_path: TIM path of the folder pushed to.
    :param path: Path of the file relative to the folder.
    :param info: SHA-1 and size of the file.
    :param user: The pushing user.
    :param index: Uploads of the folder read before; without it, they are
        read now.
    :return: The block of the upload, or None.
    """
    index = index or UploadIndex(root_path)
    parsed = PurePosixPath(path)
    folder_path = str(parsed.parent).lstrip(".")
    docs = index.documents_in(
        join_location(root_path, folder_path) if folder_path else root_path
    )
    for doc in docs or []:
        if not user.has_view_access(doc):
            continue
        upload = index.newest(doc.block, parsed.name)
        if upload is not None and same_content(upload, info):
            return upload.block
    upload = UploadedFile.find_by_id(info.id) if info.id is not None else None
    if (
        upload is not None
        and upload.block.type_id in (BlockType.Image.value, BlockType.File.value)
        and upload.filesystem_path.is_file()
        and same_content(upload, info)
        and any(
            index.in_folder(parent.id) and user.has_view_access(parent)
            for parent in upload.block.parents
        )
    ):
        return upload.block
    return None


def _safe_relative_path(path: str) -> bool:
    """Tell whether a path stays inside the folder it is relative to."""
    parts = path.split("/")
    return (
        bool(path)
        and "\\" not in path
        and all(part and part not in (".", "..") for part in parts)
    )


def read_files_manifest(value: Any) -> dict[str, FileInfo]:
    """Validate a files manifest: a list of {path, sha1, size, id}.

    :param value: The parsed JSON; size and id may be missing, as tim_sync
        does not know the ids.
    :return: SHA-1, size and id by path.
    :raises ValueError: If the manifest is invalid.
    """
    if not isinstance(value, list):
        raise ValueError("The files manifest must be a list.")
    result: dict[str, FileInfo] = {}
    for item in value:
        size, file_id = (
            (item.get("size"), item.get("id"))
            if isinstance(item, dict)
            else (None, None)
        )
        if (
            not isinstance(item, dict)
            or not isinstance(item.get("path"), str)
            or not isinstance(item.get("sha1"), str)
            or not re.fullmatch(r"[0-9a-f]{40}", item["sha1"])
            or (size is not None and (not isinstance(size, int) or size < 0))
            or (file_id is not None and valid_id(file_id) is None)
            or not _safe_relative_path(item["path"])
        ):
            raise ValueError("Invalid entry in the files manifest.")
        result[item["path"]] = FileInfo(item["sha1"], size, file_id)
    return result
