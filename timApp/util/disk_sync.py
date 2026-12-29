"""Make sure that written files are on the disk, many files at once if possible.

After a power failure, a file that was written and renamed may be empty if it was
not flushed to the disk. Flushing takes tens of milliseconds on a hard disk, so
a document with hundreds of blocks takes a long time if each block is flushed.
"""

import ctypes
import os
from collections.abc import Iterator
from contextlib import contextmanager
from contextvars import ContextVar
from pathlib import Path

_to_flush: ContextVar[list[str] | None] = ContextVar("files_to_flush", default=None)
"""The files written in flushed_together, or None outside it."""


def flush_or_postpone(fd: int, final_path: str) -> None:
    """Flush a written file to the disk, or leave it to flushed_together.

    :param fd: File descriptor of the file; its data has been written.
    :param final_path: The path that the file gets after this.
    """
    postponed = _to_flush.get()
    if postponed is None:
        os.fsync(fd)
    else:
        postponed.append(final_path)


@contextmanager
def flushed_together(folder: Path) -> Iterator[None]:
    """Flush the files written in the block once, at its end.

    The files must not be needed after a power failure before the block ends:
    use this for a new document, before it is committed to the database.

    :param folder: A folder on the same file system as the files.
    :return: Nothing; use as a context manager.
    """
    if _to_flush.get() is not None:
        # The outer block flushes these too.
        yield
        return
    written: list[str] = []
    token = _to_flush.set(written)
    try:
        yield
    finally:
        _to_flush.reset(token)
        if written and not _flush_file_system(folder):
            _flush_files(written)


def _flush_file_system(folder: Path) -> bool:
    """Flush everything that waits for writing on a file system.

    :param folder: A folder on the file system.
    :return: False if the system cannot do it or it failed.
    """
    try:
        # Python has only os.sync, which flushes the other disks too.
        syncfs = ctypes.CDLL(None, use_errno=True).syncfs
    except (AttributeError, OSError, TypeError):
        return False
    fd = os.open(folder, os.O_RDONLY)
    try:
        return bool(syncfs(fd) == 0)
    finally:
        os.close(fd)


def _flush_files(paths: list[str]) -> None:
    """Flush files one by one.

    :param paths: Paths of the files; one that has been removed is left out.
    """
    for path in dict.fromkeys(paths):
        try:
            fd = os.open(path, os.O_RDONLY)
        except FileNotFoundError:
            continue
        try:
            os.fsync(fd)
        finally:
            os.close(fd)
