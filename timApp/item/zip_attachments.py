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
import re
from dataclasses import dataclass
from pathlib import PurePosixPath
from typing import Any, Callable, Iterable
from urllib.parse import urlparse

from timApp.document.docentry import DocEntry
from timApp.document.docinfo import DocInfo
from timApp.document.document import Document
from timApp.document.documentparser import DocumentParser
from timApp.document.viewcontext import default_view_ctx
from timApp.folder.folder import Folder
from timApp.item.block import Block, BlockType
from timApp.item.validation import validate_item
from timApp.timdb.sqa import db
from timApp.upload.uploadedfile import UploadedFile
from timApp.user.user import User
from timApp.user.usergroup import UserGroup
from timApp.util.utils import join_location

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
)


@dataclass
class Attachment:
    path: str
    data: bytes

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
        return hashlib.sha1(self.data).hexdigest()


def is_attachment_path(path: str, metadata: dict[str, dict[str, Any]]) -> bool:
    """Tell whether a file of a ZIP is an attachment rather than a document.

    :param path: Path of the file in the ZIP.
    :param metadata: ZIP metadata by path; a document listed there may
        have a dot in its name.
    :return: True if the name has an extension and the metadata does not
        call it a document.
    """
    name = path.rsplit("/", 1)[-1]
    return "." in name and metadata.get(path, {}).get("type") != "document"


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
    texts: Iterable[str], root_path: str, host: str
) -> set[tuple[str, str]]:
    """Find the references to documents of a folder in expanded markdown.

    :param texts: Markdown with macros expanded.
    :param root_path: TIM path of the folder.
    :param host: Host name of this TIM; a reference with another host is
        not to this TIM.
    :return: Pairs of document path relative to the folder and file name.
    """
    prefix = f"{root_path}/" if root_path else ""
    result: set[tuple[str, str]] = set()
    for text in texts:
        for ref_host, path, name in REFERENCE.findall(text):
            if ref_host and ref_host != host:
                continue
            path = path.strip("/")
            if path.startswith(prefix) and len(path) > len(prefix):
                result.add((path[len(prefix) :], name))
    return result


def expanded_texts(doc: DocInfo, wanted: Callable[[str], bool]) -> list[str]:
    """Return the expanded markdown of the wanted blocks of a document.

    Macros are expanded as in viewing the document, with its preambles
    but without a user; blocks with nomacros keep their text.

    :param doc: The document.
    :param wanted: Tells from the markdown of a block whether to expand it;
        expanding every block of many documents would be slow.
    :return: Expanded markdown of each such block.
    """
    # A new Document, so that nothing cached before the import is used.
    document = Document(doc.id)
    document.docinfo = doc
    macroinfo = document.get_settings().get_macroinfo(default_view_ctx)
    return [
        par.get_expanded_markdown(macroinfo, ignore_errors=True)
        for par in document.get_paragraphs()
        if wanted(par.get_markdown())
    ]


def attachment_documents(
    attachments: list[Attachment],
    references: Iterable[tuple[str, str]],
    documents: set[str],
) -> dict[str, list[str]]:
    """Tell which documents each attachment goes to.

    :param attachments: Attachments of the ZIP.
    :param references: Pairs of document path and file name that the
        documents refer to, relative to the imported folder.
    :param documents: Paths of the ZIP documents; a reference to another
        document is used only if it is a files document.
    :return: Paths of the target documents by attachment path.
    """
    referred: dict[tuple[str, str], set[str]] = {}
    for doc_path, name in references:
        parsed = PurePosixPath(doc_path)
        if doc_path not in documents and parsed.name != FILES_DOCUMENT_NAME:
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
    root_path: str, documents: set[str], names: set[str], changed: set[str]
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
    :return: Pairs of document path relative to the folder and file name
        by the path of the document that refers to them.
    """
    from timApp.tim_app import app

    host = urlparse(app.config["TIM_HOST"]).netloc

    def mentions_name(markdown: str) -> bool:
        return any(name in markdown for name in names)

    def may_refer(markdown: str) -> bool:
        return (
            "/images/" in markdown
            or "/files/" in markdown
            or "%%" in markdown
            or mentions_name(markdown)
        )

    result: dict[str, set[tuple[str, str]]] = {}
    for path in sorted(documents):
        wanted = may_refer if path in changed else mentions_name
        if not names and wanted is mentions_name:
            continue
        doc = DocEntry.find_by_path(join_location(root_path, path))
        if doc is not None:
            result[path] = document_references(
                expanded_texts(doc, wanted), root_path, host
            )
    return result


def missing_files(
    root_path: str,
    references: dict[str, set[tuple[str, str]]],
    changed: set[str],
    attachments: list[Attachment],
) -> list[dict[str, str]]:
    """Find the files that changed documents refer to but that are nowhere.

    A file is missing if the ZIP does not have it in the folder of the
    document referred to and that document in TIM has no file of the name.

    :param root_path: TIM path of the imported folder.
    :param references: References by the path of the referring document.
    :param changed: Paths of the documents created or changed by the import.
    :param attachments: Attachments of the ZIP.
    :return: {document, path} for each missing file, path relative to the
        folder as the file would be in the ZIP.
    """
    in_zip = {attachment.path for attachment in attachments}
    missing: list[dict[str, str]] = []
    for doc_path in sorted(changed & references.keys()):
        for target, name in sorted(references[doc_path]):
            folder = str(PurePosixPath(target).parent).lstrip(".")
            path = join_location(folder, name) if folder else name
            if path in in_zip:
                continue
            doc = DocEntry.find_by_path(join_location(root_path, target))
            if doc is not None and UploadedFile.find_first_child(doc.block, name):
                continue
            missing.append({"document": doc_path, "path": path})
    return missing


def attach_files(
    root_path: str,
    attachments: list[Attachment],
    documents: set[str],
    imported: set[str],
    changed: set[str],
    user: User,
    owner: UserGroup,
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
    :return: attached and unchanged as lists of {path, document}, skipped
        as a list of {path, reason}, missing as a list of {document, path}
        of files that changed documents refer to but that are nowhere, and
        documents as the paths of the documents that got files, which an
        import must not delete.
    """
    attached: list[dict[str, str]] = []
    unchanged: list[dict[str, str]] = []
    skipped: list[dict[str, str]] = []
    used_documents: set[str] = set()
    uploads: dict[tuple[str, str], Block] = {}
    by_document = zip_references(
        root_path, documents, {a.name for a in attachments}, changed
    )
    references = set().union(*by_document.values())
    targets = attachment_documents(attachments, references, documents)
    for attachment in attachments:
        sha1 = attachment.sha1
        for doc_path in targets[attachment.path]:
            if doc_path in documents and doc_path not in imported:
                skipped.append(
                    {
                        "path": attachment.path,
                        "reason": _("The document of the file was skipped."),
                    }
                )
                continue
            target = join_location(root_path, doc_path)
            doc = DocEntry.find_by_path(target)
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
            newest = UploadedFile.find_first_child(doc.block, attachment.name)
            if newest is not None and newest.sha1_digest == sha1:
                uploads.setdefault(key, newest.block)
                unchanged.append(result)
                continue
            block = uploads.get(key)
            # An older upload of the document cannot be linked again.
            if block is None or block in doc.block.children:
                upload = UploadedFile.save_new(
                    attachment.name, attachment.block_type, file_data=attachment.data
                )
                upload.block.set_owner(owner)
                block = upload.block
                uploads[key] = block
            doc.block.children.append(block)
            attached.append(result)
    return {
        "attached": attached,
        "unchanged": unchanged,
        "skipped": skipped,
        "missing": missing_files(root_path, by_document, changed, attachments),
        "documents": used_documents,
    }
