"""Chat messages: blocks with the class chat, where the replies follow a message."""

from datetime import timedelta

from timApp.auth.sessioninfo import get_current_user_group, logged_in
from timApp.document.changelogentry import OperationType
from timApp.document.docparagraph import DocParagraph
from timApp.document.document import Document
from timApp.util.utils import get_current_time

MAX_AGE_TO_REMOVE = timedelta(minutes=5)
"""How old a message can be when it is deleted without leaving a mark."""

MAX_ENTRIES_TO_READ = 1000
"""How many of the newest changes are read to find out when a message was sent."""


def get_level_class(doc: Document) -> str:
    """
    Get the class that tells the level of a reply when a number is added to it.

    The browser has the same default in getLevelClass.

    :param doc: The document.
    :return: The start of the class.
    """
    for button in doc.get_settings().get_edit_buttons() or []:
        if button.get("action") == "add_below" and button.get("level_class"):
            return button["level_class"]
    return "chatReply"


def get_message_level(par: DocParagraph, level_class: str) -> int:
    """
    Get the level of a message.

    :param par: The paragraph.
    :param level_class: The start of the class that tells the level.
    :return: The level: 0 for a message that is not a reply and for other paragraphs.
    """
    levels = [
        int(number)
        for c in par.classes or []
        if c.startswith(level_class)
        and (number := c.removeprefix(level_class)).isdecimal()
    ]
    return max(levels, default=0)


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
    level_class = get_level_class(doc)
    following = doc.get_paragraph(par_ids[after])
    return get_message_level(following, level_class) > get_message_level(
        par, level_class
    )


def can_remove_message(doc: Document, par: DocParagraph) -> bool:
    """
    Tell whether the current user can delete a message without leaving a mark.

    That is for correcting a mistake at once: nobody else has written in the message,
    it has just been sent and it has no replies. Otherwise those who have seen the
    message must see that it has been deleted.

    :param doc: The document.
    :param par: The paragraph of the message.
    :return: Whether the message can be removed.
    """
    changes = [
        e
        for e in doc.get_changelog(MAX_ENTRIES_TO_READ).entries
        if e.par_id == par.get_id()
    ]
    if not changes or changes[-1].op.op not in (
        OperationType.Add,
        OperationType.Insert,
    ):
        return False
    own_group = get_current_user_group()
    return (
        logged_in()
        and all(e.group_id == own_group for e in changes)
        and get_current_time() - changes[-1].time <= MAX_AGE_TO_REMOVE
        and not has_replies(doc, par)
    )
