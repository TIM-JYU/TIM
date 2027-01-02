"""Where the files of documents are in the ZIP of a folder.

A file is either in the folder of its document, as kuva.png beside the
document moniste, or in the folder of its own document under local.files, as
local.files/moniste/kuva.png. The folder of a file in local.files tells
its document, so documents can have different files of the same name. A
subfolder has a local.files of its own.

A folder in TIM cannot have a dot in its name, so local.files is never a
folder of TIM.
"""

from collections.abc import Iterable

LOCAL_FILES_FOLDER = "local.files"


def in_local_files(path: str) -> bool:
    """Tell whether a path is local.files or something in it.

    :param path: Path in the ZIP; that of a folder without a slash at the end.
    :return: True if it is, also if the place is not valid for a file.
    """
    return LOCAL_FILES_FOLDER in path.split("/")


def owner_path(path: str) -> str | None:
    """Tell which document a file in local.files belongs to.

    :param path: Path of the file in the ZIP.
    :return: Path of the document in the ZIP, such as sub/moniste for
        sub/local.files/moniste/kuva.png. None if the file is not in
        local.files, or is not right in the folder of a document there.
    """
    *folder, place, document, _name = ["", "", *path.split("/")]
    folder = [part for part in folder if part]
    if place != LOCAL_FILES_FOLDER or LOCAL_FILES_FOLDER in (*folder, document):
        return None
    return "/".join([*folder, document])


def own_file_path(document: str, name: str) -> str:
    """Return the place in local.files of a file of a document.

    :param document: Path of the document in the ZIP.
    :param name: Name of the file.
    :return: Such as sub/local.files/moniste/kuva.png.
    """
    *folder, document_name = document.split("/")
    return "/".join([*folder, LOCAL_FILES_FOLDER, document_name, name])


def beside_document(path: str) -> str:
    """Return the place of a file if it were beside its document.

    :param path: Path of the file in the ZIP.
    :return: Such as sub/kuva.png for sub/local.files/moniste/kuva.png. A path
        that is not in local.files is returned as such.
    """
    owner = owner_path(path)
    if owner is None:
        return path
    return "/".join([*owner.split("/")[:-1], path.rsplit("/", 1)[-1]])


FILES_DOCUMENT_NAME = "files"
"""Name of the document that gets the files that no document refers to."""


def is_library_name(path: str) -> bool:
    """Tell whether a document is the one that has the files of its folder.

    :param path: Path of the document.
    :return: True if it is the files document.
    """
    return path.rsplit("/", 1)[-1] == FILES_DOCUMENT_NAME


class FilePlaces:
    """Decides where an export puts the files of the documents.

    They go to local.files, but those of a folder that has only the files
    document, such as a folder of images, are right in the folder.
    """

    def __init__(self, libraries: set[str], items: Iterable[str] = ()) -> None:
        """Remember the folders.

        :param libraries: Paths of the files documents that are alone in their
            folder.
        :param items: Paths of the documents and folders in the ZIP.
        """
        self._libraries = libraries
        # Names that differ only in case are the same file in Windows.
        self._items = {path.lower() for path in items}

    def place(self, document: str, name: str) -> str:
        """Return the place of a file of a document.

        :param document: Path of the document in the ZIP.
        :param name: Name of the file.
        :return: Path of the file in the ZIP.
        """
        beside = "/".join([*document.split("/")[:-1], name])
        own_name = name.lower()
        if (
            document in self._libraries
            and beside.lower() not in self._items
            # The names that the ZIP itself and tim_sync use.
            and not own_name.startswith(".tim")
            and own_name not in ("tim_sync.py", LOCAL_FILES_FOLDER)
        ):
            return beside
        return own_file_path(document, name)
