"""
Contains course related routes.
"""

from flask import current_app, Response
from sqlalchemy.orm import selectinload

from timApp.auth.sessioninfo import get_current_user_object
from timApp.bookmark.bookmarks import BookmarkDictGroup
from timApp.document.docentry import DocEntry, get_documents
from timApp.folder.folder import Folder
from timApp.item.block import Block
from timApp.item.folder_copy import do_copy_folder
from timApp.util.flask.requesthelper import NotExist
from timApp.util.flask.responsehelper import json_response
from timApp.util.flask.typedblueprint import TypedBlueprint

course_blueprint = TypedBlueprint("course", __name__, url_prefix="/courses")


@course_blueprint.get("/settings")
def get_course_settings() -> Response:
    """
    Get course settings from the designated settings document.
    :return: Settings from the course settings.
    """
    d = DocEntry.find_by_path("settings/courses")
    if not d:
        return json_response({})
    return json_response(d.document.get_settings().get_yaml_block().values)


@course_blueprint.get("/documents/<string:foldername>")
def get_documents_from_bookmark_folder(foldername: str) -> Response:
    """
    Gets documents and their tags based on a bookmark folder name.

    :param foldername:
    :return:
    """
    if not current_app.config["BOOKMARKS_ENABLED"]:
        return json_response([])
    folder: BookmarkDictGroup | None = None
    paths = []
    bookmark_folders = get_current_user_object().bookmarks
    for bookmark_folder in bookmark_folders.as_dict():
        if bookmark_folder["name"] == foldername:
            folder = bookmark_folder
    if folder is not None:
        for bookmark in folder["items"]:
            paths.append(bookmark["link"].replace("/view/", "", 1))
    else:
        return json_response([])
    # noinspection protected-member
    docs = get_documents(
        filter_user=get_current_user_object(),
        custom_filter=DocEntry.name.in_(paths),
        query_options=selectinload(DocEntry._block).selectinload(Block.tags),
    )
    return json_response(docs)


@course_blueprint.post("/from-template")
def create_course_from_template(copy_to_path: str, copy_from_path: str) -> Response:
    """
    Create a course from a template.
    :param copy_to_path: Whole path to copy to, including a name of new folder as last part of path.
    :param copy_from_path: Path from which to copy template.
    :return: Response, containing url to created document
    """
    folder = Folder.find_by_path(copy_from_path)
    if not folder:
        raise NotExist("No template folder found.")

    copied = do_copy_folder(folder_id=folder.id, destination=copy_to_path, exclude=None)

    return json_response({"url": copied[0].url})
