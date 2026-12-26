import os
import re
from pathlib import Path
from typing import Optional, NamedTuple, Union

import magic
from sqlalchemy import select, Select
from werkzeug.utils import secure_filename

from timApp.answer.answer_models import AnswerUpload
from timApp.document.docentry import DocEntry
from timApp.document.docinfo import DocInfo
from timApp.item.block import insert_block, Block, BlockType
from timApp.item.blockassociation import BlockAssociation
from timApp.item.item import ItemBase
from timApp.timdb.dbaccess import get_files_path
from timApp.timdb.exceptions import TimDbException
from timApp.timdb.newest import newest_first
from timApp.timdb.sqa import db, run_sql
from timApp.user.user import User
from timApp.util.file_utils import compute_file_sha1
from timApp.util.flask.requesthelper import RouteException

DIR_MAPPING = {
    BlockType.File: "files",
    BlockType.Image: "images",
    BlockType.Upload: "uploads",
}


class PluginUploadInfo(NamedTuple):
    """Additional information required for saving a :class:`PluginUpload`."""

    task_id_name: str
    doc: DocInfo
    user: User


# SHA-1 digests of upload files by path, with the size and modification
# time of the file that each was computed from.
_sha1_cache: dict[Path, tuple[int, int, str]] = {}
# The cache is emptied when it grows over this, so that it does not grow
# without limit in a long-running worker.
SHA1_CACHE_MAX = 100_000


def cached_file_sha1(path: Path, cache_file: Path) -> str:
    """Return the SHA-1 digest of a file, reading the file only if needed.

    The digest is kept in memory and in cache_file, with the size and
    modification time of the file. It is used while they are the same, so
    a changed file is read again. The cache file can be deleted at any time;
    it is then written again.

    :param path: The file.
    :param cache_file: Where the digest of the file is kept.
    :return: The digest as hexadecimal text.
    :raises OSError: If the file cannot be read.
    """
    stat = path.stat()
    stamp = (stat.st_size, stat.st_mtime_ns)
    kept = _sha1_cache.get(path)
    if kept is not None and kept[:2] == stamp:
        return kept[2]
    try:
        size, mtime, digest = cache_file.read_text(encoding="ascii").split()
        if (int(size), int(mtime)) == stamp and len(digest) == 40:
            _remember_sha1(path, stamp, digest)
            return digest
    except (OSError, ValueError):
        pass
    digest = compute_file_sha1(path)
    _remember_sha1(path, stamp, digest)
    try:
        cache_file.parent.mkdir(parents=True, exist_ok=True)
        # Written whole under another name, so that another worker never
        # reads half of it.
        part = cache_file.with_name(f"{cache_file.name}.{os.getpid()}.part")
        part.write_text(f"{stamp[0]} {stamp[1]} {digest}\n", encoding="ascii")
        os.replace(part, cache_file)
    except OSError:
        # Without the cache file, the digest is computed again next time.
        pass
    return digest


def forget_sha1_digests() -> None:
    """Empty the digests kept in memory; the cache files are kept."""
    _sha1_cache.clear()


def _remember_sha1(path: Path, stamp: tuple[int, int], digest: str) -> None:
    """Keep the digest of a file in memory.

    :param path: The file.
    :param stamp: Its size and modification time in nanoseconds.
    :param digest: Its SHA-1 digest.
    """
    if len(_sha1_cache) >= SHA1_CACHE_MAX:
        _sha1_cache.clear()
    _sha1_cache[path] = (*stamp, digest)


def get_storage_path(block_type: BlockType):
    """Gets the storage path for the given block type.

    :param block_type: The block type.
    :return: The storage path.
    """
    return get_files_path() / "blocks" / DIR_MAPPING[block_type]


class UploadedFile(ItemBase):
    """A file that has been uploaded by a user."""

    def __init__(self, b: Block):
        self._block = b

    @staticmethod
    def find_by_id(block_id: int) -> Optional["UploadedFile"]:
        b: Block | None = db.session.get(Block, block_id)
        return UploadedFile._wrap(b)

    @staticmethod
    def get_all_children_query(block: Block) -> Select[Block]:
        """
        Returns a query for the child blocks (for example attachments) of a block, newest first by creation time.

        :param block: The parent block.
        :return: The query.
        """
        return (
            select(Block)
            .join(BlockAssociation, BlockAssociation.child == Block.id)
            .filter((BlockAssociation.parent == block.id))
            .order_by(*newest_first(Block.created, Block.id))
        )

    @staticmethod
    def find_all_children(block: Block) -> list["UploadedFile"]:
        bs = run_sql(UploadedFile.get_all_children_query(block)).scalars().all()
        result = []
        for b in bs:
            f = UploadedFile._wrap(b)
            if f:
                result.append(f)
        return result

    @staticmethod
    def find_first_child(block: Block, name: str) -> Optional["UploadedFile"]:
        b = (
            run_sql(
                UploadedFile.get_all_children_query(block)
                .filter(Block.description == name)
                .limit(1)
            )
            .scalars()
            .first()
        )
        return UploadedFile._wrap(b)

    @staticmethod
    def from_block(b: Block | None) -> Optional["UploadedFile"]:
        """Return the upload of a block.

        :param b: The block, or None.
        :return: The upload, or None if the block is not one.
        """
        return UploadedFile._wrap(b)

    @staticmethod
    def _wrap(b: Block | None) -> Optional["UploadedFile"]:
        if not b:
            return None
        klass = CLASS_MAPPING.get(BlockType(b.type_id))
        if not klass:
            return None
        return klass(b)

    @staticmethod
    def get_by_url(url: str) -> Optional["UploadedFile"]:
        """
        Get file matching the given URL string.

        :param url: File url as a string.
        :return: UploadedFile, StampedPDF, or None, if neither was found.
        """
        match = re.search(r"/files/(?P<id>\d+)/(?P<filename>.+)", url)
        if not match:
            return None
        file_id = int(match.group("id"))
        filename = str(match.group("filename"))
        return UploadedFile.get_by_id_and_filename(file_id, filename)

    @staticmethod
    def get_by_id_and_filename(
        file_id: int, filename: str
    ) -> Union["UploadedFile", "StampedPDF"] | None:
        """
        Get uploaded file or its stamped version in case file name differs (i.e. it has "_stamped" in it).

        :param file_id: File id.
        :param filename: File name, which may contain "_stamped".
        :return: UploadedFile, StampedPDF, or None, if neither was found.
        """
        f = UploadedFile.find_by_id(file_id)
        if not f:
            return None
        f = UploadedFile._find_stamped_pdf(f, filename)
        return f

    @staticmethod
    def _find_stamped_pdf(
        f: "UploadedFile", filename: str
    ) -> Union["UploadedFile", "StampedPDF"] | None:
        if filename != f.filename:
            # Try to find stamped PDF file.
            s = StampedPDF(f.block)
            if filename != s.filename:
                return None
            if not s.filesystem_path.exists():
                return None
            return s
        return f

    @staticmethod
    def get_by_doc_and_filename(
        doc_path: str, filename: str
    ) -> Union["UploadedFile", "StampedPDF"] | None:
        """
        Get uploaded file or its stamped version in case file name differs (i.e. it has "_stamped" in it).

        :param doc_path: Document path.
        :param filename: File name, which may contain "_stamped".
        :return: UploadedFile, StampedPDF, or None, if neither was found.
        """
        d = DocEntry.find_by_path(doc_path, fallback_to_id=True)
        if not d:
            return None
        f = UploadedFile.find_first_child(d.block, filename)
        if not f:
            return None
        f = UploadedFile._find_stamped_pdf(f, filename)
        return f

    @property
    def id(self):
        return self.block.id

    @property
    def block_type(self):
        return BlockType(self.block.type_id)

    @property
    def relative_filesystem_path(self):
        assert self.id is not None
        return Path(str(self.id)) / self.filename

    @property
    def base_path(self):
        return get_storage_path(self.block_type)

    @property
    def filesystem_path(self):
        return self.base_path / self.relative_filesystem_path

    @property
    def filename(self):
        return self.block.description

    @property
    def data(self):
        with self.filesystem_path.open(mode="rb") as f:
            return f.read()

    @property
    def size(self):
        return os.path.getsize(self.filesystem_path)

    @property
    def sha1_digest(self) -> str:
        """The SHA-1 digest of the file, read from the cache if it is there.

        :return: The digest as hexadecimal text.
        :raises OSError: If the file cannot be read.
        """
        return cached_file_sha1(
            self.filesystem_path,
            get_files_path()
            / "sha1-cache"
            / DIR_MAPPING[self.block_type]
            / str(self.id),
        )

    @property
    def content_mimetype(self):
        return get_mimetype(self.filesystem_path.as_posix())

    @property
    def is_content_pdf(self):
        return self.content_mimetype == "application/pdf"

    @classmethod
    def save_new(
        cls,
        file_filename: str,
        block_type: BlockType,
        file_data: bytes | None = None,
        original_file: Path | None = None,
        upload_info: PluginUploadInfo | None = None,
        forced_name: bool = False,
        block_id: int | None = None,
    ) -> "UploadedFile":
        """Saves a new uploaded file, image or answer upload.

        :param file_filename: The file name, or for a forced name its path.
        :param block_type: The kind of file: BlockType.File, Image or Upload.
        :param file_data: The content, or None to copy original_file.
        :param original_file: The file to copy, if file_data is None.
        :param upload_info: The document, task and user of an answer upload.
        :param forced_name: Whether file_filename is the path to save at.
        :param block_id: The id to give, such as the id of the file in the TIM
            that it was transferred from; None to take a new id.
        :return: The saved file.
        :raises TimDbException: If neither content is given or the type is wrong.
        :raises RouteException: If a forced name has the form of a normal upload.
        """
        if file_data is None and original_file is None:
            raise TimDbException(
                "Either file data or original file location must be given"
            )
        if block_type not in DIR_MAPPING:
            raise TimDbException(f"Invalid block type given: {block_type}")
        secured_name = secure_filename(file_filename)
        if block_type == BlockType.Upload:
            assert upload_info
            base_path = get_storage_path(block_type)
            path = base_path / str(upload_info.doc.id) / upload_info.task_id_name
            if not forced_name:
                path = path / upload_info.user.name
                path.mkdir(parents=True, exist_ok=True)
                file_id = len(os.listdir(path)) + 1
                path = path / str(file_id)
            else:  # /uploads/ -route wants 2 directories before the filename
                parts = file_filename.rsplit("/")
                missing = 3 - len(parts)
                if missing > 0:
                    parts = ["0"] * missing + parts
                dir_parts = [secure_filename(p) or "0" for p in parts[:-1]]
                # The path of a normal upload has the form user_name/number/filename (see above).
                # A forced name must not have the same form, so that the two kinds of paths stay apart.
                if (
                    len(dir_parts) == 2
                    and dir_parts[1].isdigit()
                    and int(dir_parts[1]) >= 1
                ):
                    raise RouteException(
                        "Illegal parameter value for 'forceUploadName'."
                    )
                for part in dir_parts:
                    path = path / part
                secured_name = secure_filename(parts[-1]) or "0"

            path = path / secured_name
            file_block = insert_block(
                block_type=block_type,
                description=path.relative_to(base_path).as_posix(),
                block_id=block_id,
            )
            au = AnswerUpload(block=file_block)
            db.session.add(au)
        else:
            file_block = insert_block(
                block_type=block_type, description=secured_name, block_id=block_id
            )
        db.session.flush()
        f = CLASS_MAPPING[block_type](file_block)
        p = f.filesystem_path
        p.parent.mkdir(parents=True, exist_ok=True)
        if file_data is not None:
            with p.open(mode="wb") as fi:
                fi.write(file_data)
        else:
            original_file.rename(p)
        return f


class StampedPDF(UploadedFile):
    @property
    def filename(self):
        return Path(self.block.description).stem + "_stamped.pdf"


class PluginUpload(UploadedFile):
    """A file that is associated with an :class:`~.Answer`."""

    @property
    def relative_filesystem_path(self) -> Path:
        return Path(self.block.description)

    @property
    def filename(self):
        return self.relative_filesystem_path.parts[-1]


CLASS_MAPPING = {
    BlockType.File: UploadedFile,
    BlockType.Image: UploadedFile,
    BlockType.Upload: PluginUpload,
}

# Mimetypes that can be displayed safely without an explicit Content-Security-Policy
SCRIPT_SAFE_MIMETYPES = {
    # The following platforms refuse to display PDFs in sandbox:
    # * Mac Safari
    # * Windows Chrome since January 2021
    "application/pdf",
    "image/gif",
    "image/jpeg",
    "image/jpg",
    "image/png",
    "video/mp4",
    "video/x-m4v",
    "video/webm",
    "application/msword",
    "text/plain",
    "text/markdown",
    "application/vnd.openxmlformats-officedocument.wordprocessingml.document",
    "application/vnd.openxmlformats-officedocument.wordprocessingml.template",
    "application/vnd.ms-access",
    "application/vnd.ms-powerpoint",
    "application/vnd.openxmlformats-officedocument.presentationml.presentation",
    "application/vnd.openxmlformats-officedocument.presentationml.template",
    "application/vnd.openxmlformats-officedocument.presentationml.slideshow",
    "application/vnd.ms-excel",
    "application/vnd.openxmlformats-officedocument.spreadsheetml.sheet",
    "application/vnd.openxmlformats-officedocument.spreadsheetml.template",
    "application/vnd.oasis.opendocument.text",
    "application/vnd.oasis.opendocument.presentation",
    "application/vnd.oasis.opendocument.spreadsheet",
}

WHITELIST_MIMETYPES = SCRIPT_SAFE_MIMETYPES | {
    "image/svg+xml",
    "text/xml",
    "application/octet-stream",
    "application/vnd.ms-word.document.macroEnabled.12",
    "application/vnd.ms-word.template.macroEnabled.12",
    "application/vnd.ms-excel.sheet.macroEnabled.12",
    "application/vnd.ms-excel.template.macroEnabled.12",
    "application/vnd.ms-excel.addin.macroEnabled.12",
    "application/vnd.ms-excel.sheet.binary.macroEnabled.12",
    "application/vnd.ms-powerpoint.addin.macroEnabled.12",
    "application/vnd.ms-powerpoint.presentation.macroEnabled.12",
    "application/vnd.ms-powerpoint.template.macroEnabled.12",
    "application/vnd.ms-powerpoint.slideshow.macroEnabled.12",
}

REMAP_MIMETYPES = {
    "application/csv": "text/csv",
}

# Simple mapping for checking against file mimetype vs. file extension
# Used when converting user supplied document files to markdown
ALLOWED_DOC_IMPORT_EXT_MIMETYPES = {
    "docx": "application/vnd.openxmlformats-officedocument.wordprocessingml.document",
    "odt": "application/vnd.oasis.opendocument.text",
    "txt": "text/plain",
    "md": "text/markdown",
    "tex": "text/plain",
}


def is_script_safe_mimetype(mimetype: str) -> bool:
    return mimetype in SCRIPT_SAFE_MIMETYPES


def get_mimetype(p):
    mime = magic.Magic(mime=True)
    mt = mime.from_file(p)
    if mt == "image/svg":
        mt += "+xml"
    if isinstance(mt, bytes):
        mt = mt.decode("utf-8")
    if remapped := REMAP_MIMETYPES.get(mt):
        mt = remapped
    if mt not in WHITELIST_MIMETYPES:
        if mt.startswith("text/"):
            mt = "text/plain"
        else:
            mt = "application/octet-stream"
    return mt
