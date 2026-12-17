"""Attach the images and other files of a ZIP to TIM documents.

A file in a ZIP is an attachment when its name has an extension. A
document of the same folder refers to it as ``/images/%%docpath%%/name``
or ``/files/%%docpath%%/name``; the file is attached to each such
document. A file is attached to the folder's ``files`` document when a document
of the folder refers to it as ``/images/%%docdir%%/files/name`` (or with
``/files/``), or when no document of the folder refers to it at all. The files document gets a list item that
shows or links each of its files.

An attachment whose newest upload of the same name in the document has
the same content is not uploaded again, and one content is uploaded only
once in an import: the other documents get the same upload.
"""

import hashlib
import re
from dataclasses import dataclass
from pathlib import PurePosixPath
from typing import Any

from timApp.document.docentry import DocEntry
from timApp.document.documentparser import DocumentParser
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
FILES_DOCUMENT_REFERENCE = re.compile(
    rf"/(?:images|files)/%%docdir%%/{FILES_DOCUMENT_NAME}/([\w.-]+)"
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


def attachment_documents(
    attachments: list[Attachment], documents: dict[str, str]
) -> dict[str, list[str]]:
    """Tell which documents each attachment goes to.

    :param attachments: Attachments of the ZIP.
    :param documents: Markdown of the ZIP documents by path.
    :return: Paths of the target documents by attachment path.
    """
    names = {path: referred_names(content) for path, content in documents.items()}
    files_names = {
        path: set(FILES_DOCUMENT_REFERENCE.findall(with_macros(content)))
        for path, content in documents.items()
    }
    result: dict[str, list[str]] = {}
    for attachment in attachments:
        same_folder = [
            path
            for path in sorted(documents)
            if str(PurePosixPath(path).parent).lstrip(".") == attachment.folder
        ]
        targets = [path for path in same_folder if attachment.name in names[path]]
        files_document = (
            join_location(attachment.folder, FILES_DOCUMENT_NAME)
            if attachment.folder
            else FILES_DOCUMENT_NAME
        )
        if not targets or any(
            attachment.name in files_names[path] for path in same_folder
        ):
            if files_document not in targets:
                targets.append(files_document)
        result[attachment.path] = targets
    return result


def attach_files(
    root_path: str,
    attachments: list[Attachment],
    documents: dict[str, str],
    imported: set[str],
    user: User,
    owner: UserGroup,
) -> dict[str, Any]:
    """Attach the files of a ZIP to TIM documents.

    The caller commits.

    :param root_path: TIM path of the folder the ZIP is imported to.
    :param attachments: Attachments of the ZIP.
    :param documents: Markdown of the ZIP documents by path.
    :param imported: Paths of the ZIP documents that were imported; files
        of a skipped document are skipped too.
    :param user: The importing user.
    :param owner: Owner of new documents and uploads.
    :return: attached and unchanged as lists of {path, document}, skipped
        as a list of {path, reason}, and documents as the paths of the
        documents that got files, which an import must not delete.
    """
    attached: list[dict[str, str]] = []
    unchanged: list[dict[str, str]] = []
    skipped: list[dict[str, str]] = []
    used_documents: set[str] = set()
    uploads: dict[tuple[str, str], Block] = {}
    targets = attachment_documents(attachments, documents)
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
        "documents": used_documents,
    }
