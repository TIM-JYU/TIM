"""The buttons that the setting edit_buttons gives to blocks, as in a chat."""

import re
from collections.abc import Iterable
from datetime import timedelta
from typing import Any

from flask_babel import gettext

from timApp.auth.sessioninfo import get_current_user_group, logged_in
from timApp.document.changelogentry import OperationType
from timApp.document.docparagraph import DocParagraph
from timApp.document.document import Document
from timApp.document.prepared_par import ButtonGroup
from timApp.util.utils import get_current_time

DEFAULT_REMOVE_MINUTES = 5
"""How old a message can be when it is deleted without leaving a mark."""

MAX_ENTRIES_TO_READ = 1000
"""How many of the newest changes are read to find out when a message was sent."""


BUTTON_CLASSES = {
    "add_below": "addBelow",
    "edit": "editBlock",
    "delete": "deleteBlock",
}
"""The classes of the buttons by the action. The browser acts by the class."""

BUTTONS_IN_TEXT = re.compile(
    r"\.(addBelow|editBlock|deleteBlock|editChat|deleteChat)\b"
)
"""The buttons that are written in the text of a paragraph, as in old messages."""

DEFAULT_BUTTONS = "default"
"""The value of a group that has the usual buttons."""

MAX_INDENT_LEVEL = 5
"""The level after which the replies are not indented more, for narrow screens."""


def get_button_text(button: dict[str, Any]) -> str:
    """
    Get the text of a button.

    :param button: The button in the setting.
    :return: The text in the setting, or the usual text in the language of the user.
    """
    if text := button.get("text"):
        return str(text)
    match button.get("action"):
        case "add_below":
            return gettext("Reply")
        case "edit":
            return gettext("Edit")
        case _:
            return gettext("Delete")


def get_button_errors(groups: Any) -> list[str]:
    """
    Find the errors in the setting edit_buttons, as they are otherwise not seen.

    :param groups: The value of the setting as it is written, None if it is not set.
    :return: The errors, empty if there are none.
    """
    if groups is None:
        return []
    if not isinstance(groups, dict):
        return [
            "edit_buttons must have the buttons under the class of the blocks that "
            "get them, for example chat:"
        ]
    errors = []
    for name, buttons in groups.items():
        if buttons == DEFAULT_BUTTONS:
            continue
        if not isinstance(buttons, list):
            errors.append(
                f"edit_buttons: {name} must have a list of buttons or {DEFAULT_BUTTONS}"
            )
            continue
        for button in buttons:
            action = button.get("action") if isinstance(button, dict) else button
            if not isinstance(button, dict) or action not in BUTTON_CLASSES:
                errors.append(
                    f"edit_buttons: a button of {name} has an unknown action {action}. "
                    f"The actions are: {', '.join(BUTTON_CLASSES)}"
                )
    return errors


def find_button_group(classes: Iterable[str], groups: Iterable[str]) -> str | None:
    """
    Get the class by which a paragraph gets its buttons.

    :param classes: The classes of the paragraph.
    :param groups: The classes in the setting edit_buttons.
    :return: The first class of the setting that the paragraph has, if any.
    """
    own = set(classes)
    return next((name for name in groups if name in own), None)


def get_button_setting(par: DocParagraph, action: str, name: str) -> Any:
    """
    Get a parameter of a button from the setting edit_buttons.

    :param par: The paragraph that has the button.
    :param action: The action of the button.
    :param name: The name of the parameter.
    :return: The value, or None if the button does not have it.
    """
    groups = par.doc.get_settings().get_edit_buttons()
    group = find_button_group(par.classes or [], groups)
    buttons = groups[group] if group else []
    return next((b.get(name) for b in buttons if b.get("action") == action), None)


def get_level_class(par: DocParagraph) -> str:
    """
    Get the class that tells the level of a reply when a number is added to it.

    The browser has the same default in getReplyPlace.

    :param par: The paragraph that the replies are for.
    :return: The start of the class.
    """
    level_class = get_button_setting(par, "add_below", "level_class")
    groups = par.doc.get_settings().get_edit_buttons()
    return level_class or f"{find_button_group(par.classes or [], groups) or ''}Reply"


def get_remove_minutes(par: DocParagraph) -> float:
    """
    Get the time during which a paragraph can be deleted without leaving a mark.

    :param par: The paragraph.
    :return: The time in minutes: 0 if a mark is always left, negative if there is no
        limit.
    """
    minutes = get_button_setting(par, "delete", "remove_minutes")
    if isinstance(minutes, bool) or not isinstance(minutes, (int, float)):
        return DEFAULT_REMOVE_MINUTES
    return minutes


def get_level(classes: Iterable[str], level_class: str) -> int:
    """
    Get the level of a paragraph.

    :param classes: The classes of the paragraph.
    :param level_class: The start of the class that tells the level.
    :return: The level: 0 for a message that is not a reply and for other paragraphs.
    """
    levels = [
        int(number)
        for c in classes
        if c.startswith(level_class)
        and (number := c.removeprefix(level_class)).isdecimal()
    ]
    return max(levels, default=0)


def get_block_buttons(
    par: DocParagraph,
    groups: dict[str, list[dict[str, Any]]],
    can_reply: bool,
    can_edit: bool,
) -> ButtonGroup | None:
    """
    Get what the setting edit_buttons gives to a paragraph on the page.

    :param par: The paragraph.
    :param groups: The setting, see DocSettings.get_edit_buttons.
    :param can_reply: Whether the user can add paragraphs.
    :param can_edit: Whether the user can edit and delete the paragraph.
    :return: The buttons, or None if the setting does not have the classes of the
        paragraph.
    """
    classes = par.classes or []
    name = find_button_group(classes, groups)
    if name is None:
        return None
    buttons = groups[name]
    level_class = next(
        (b["level_class"] for b in buttons if b.get("level_class")), f"{name}Reply"
    )
    group = ButtonGroup(
        level=min(get_level(classes, str(level_class)), MAX_INDENT_LEVEL),
        is_deleted=f"deleted{name[:1].upper()}{name[1:]}" in classes,
    )
    if not group.is_deleted and not BUTTONS_IN_TEXT.search(par.get_markdown()):
        for button in buttons:
            action = button.get("action")
            if action in BUTTON_CLASSES and (
                can_reply if action == "add_below" else can_edit
            ):
                group.buttons.append((BUTTON_CLASSES[action], get_button_text(button)))
    return group


def has_replies(doc: Document, par: DocParagraph) -> bool:
    """
    Tell whether a message has replies. The first one is always right after it.

    :param doc: The document.
    :param par: The paragraph of the message.
    :return: Whether there are replies.
    """
    par_ids = doc.get_par_ids()
    after = par_ids.index(par.get_id()) + 1
    if after == len(par_ids):
        return False
    level_class = get_level_class(par)
    following = doc.get_paragraph(par_ids[after]).classes or []
    return get_level(following, level_class) > get_level(par.classes or [], level_class)


def can_remove_message(doc: Document, par: DocParagraph) -> bool:
    """
    Tell whether the current user can delete a message without leaving a mark.

    That is for correcting a mistake at once: nobody else has written in the message,
    it has just been sent (see get_remove_minutes) and it has no replies. Otherwise
    those who have seen the message must see that it has been deleted.

    :param doc: The document.
    :param par: The paragraph of the message.
    :return: Whether the message can be removed.
    """
    minutes = get_remove_minutes(par)
    if minutes == 0 or not logged_in():
        return False
    # The whole history is needed only if old messages can be removed too.
    log = doc.get_changelog(-1 if minutes < 0 else MAX_ENTRIES_TO_READ)
    changes = [e for e in log.entries if e.par_id == par.get_id()]
    if not changes or changes[-1].op.op not in (
        OperationType.Add,
        OperationType.Insert,
    ):
        return False
    own_group = get_current_user_group()
    age = get_current_time() - changes[-1].time
    return (
        all(e.group_id == own_group for e in changes)
        and (minutes < 0 or age <= timedelta(minutes=minutes))
        and not has_replies(doc, par)
    )
