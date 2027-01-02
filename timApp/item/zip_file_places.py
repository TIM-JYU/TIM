"""Where the files of documents are in the ZIP of a folder.

A file is either in the folder of its document, as kuva.png beside the
document moniste, or in the folder of its own document under local.files, as
local.files/moniste/kuva.png. The folder of a file in local.files tells
its document, so documents can have different files of the same name. A
subfolder has a local.files of its own.

A folder in TIM cannot have a dot in its name, so local.files is never a
folder of TIM.
"""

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
