"""Who can edit a paragraph."""

from timApp.auth.accesshelper import (
    AccessDenied,
    verify_access,
    verify_edit_access,
    verify_ownership,
)
from timApp.auth.accesstype import AccessType
from timApp.auth.sessioninfo import get_current_user_object
from timApp.document.docinfo import DocInfo
from timApp.document.docparagraph import DocParagraph


def split_edit_rule(rule: str) -> tuple[list[AccessType], set[str]]:
    """
    Split the value of an edit attribute or of the setting parAuthorOnlyEdit.

    :param rule: Names of rights and groups separated by commas.
    :return: The rights and the names of the groups. A name that is not a right
        is the name of a group.
    """
    names = [name for name in (n.strip() for n in rule.split(",")) if name]
    known = AccessType.__members__
    return (
        [known[name] for name in names if name in known],
        {name for name in names if name not in known},
    )


def matches_edit_rule(d: DocInfo, rule: str) -> bool:
    """
    Tell whether the current user has one of the listed rights or groups.

    :param d: The document whose rights are checked.
    :param rule: Names of rights and groups separated by commas.
    :return: Whether one of them matches. The owner matches always.
    """
    if verify_ownership(d, require=False):
        return True
    rights, group_names = split_edit_rule(rule)
    if group_names and any(
        group.name in group_names
        for group in get_current_user_object().effective_groups
    ):
        return True
    return any(verify_access(d, right, require=False) for right in rights)


def is_par_author(par: DocParagraph) -> bool | None:
    """
    Tell whether the current user has written or edited a paragraph.

    :param par: The paragraph.
    :return: Whether the user is an author, or None if no author is known.
    """
    authors = par.doc.get_changelog(-1).get_authorinfo([par]).get(par.get_id())
    if authors is None:
        return None
    return get_current_user_object().name in authors.usernames


def verify_par_edit_access(par: DocParagraph) -> None:
    """
    Verify that the current user can edit a paragraph.

    The user can edit if

    - he is an owner of the document,
    - the edit attribute of the paragraph lists a right or a group that he has,
    - the document has the setting parAuthorOnlyEdit and he is an author of the
      paragraph, or
    - the paragraph has no edit attribute, and he has a right or a group that
      parAuthorOnlyEdit lists, or the edit right if the setting is not used.

    :param par: The paragraph.
    :raises AccessDenied: If the user cannot edit the paragraph.
    """
    d = par.doc.get_docinfo()
    own_rule = par.get_attr("edit")
    if matches_edit_rule(d, "owner" if own_rule is None else own_rule):
        return
    author_rule = par.doc.get_settings().par_author_only_edit()
    is_author = is_par_author(par) if author_rule is not None else None
    if is_author:
        return
    if own_rule is not None:
        rights = split_edit_rule(own_rule)[0] or [AccessType.owner]
        names = " or ".join(right.name for right in rights)
        raise AccessDenied(
            f"Only users with {names} access can edit this paragraph ({par.get_id()})."
        )
    if author_rule is not None and is_author is not None:
        if not matches_edit_rule(d, author_rule):
            raise AccessDenied(
                f"Only the author can edit this paragraph ({par.get_id()})."
            )
        return
    verify_edit_access(
        d,
        message=f"Only users with edit access can edit this paragraph ({par.get_id()}).",
    )
