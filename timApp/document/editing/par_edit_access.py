"""Who can edit a paragraph or change the settings of a document."""

from collections.abc import Collection, Iterable, Sequence
from dataclasses import dataclass, field
from difflib import SequenceMatcher

from timApp.auth.accesshelper import (
    AccessDenied,
    verify_access,
    verify_edit_access,
    verify_ownership,
)
from timApp.auth.accesstype import AccessType
from timApp.auth.sessioninfo import get_current_user_object
from timApp.document.changelog import AuthorInfo
from timApp.document.docinfo import DocInfo
from timApp.document.docparagraph import DocParagraph
from timApp.document.document import Document
from timApp.user.user import User


@dataclass
class KnownAccess:
    """
    What is already known when many paragraphs of a page are checked for a user.

    Use this only for one page: the rights may change later in the same request.
    """

    authors: dict[str, AuthorInfo]
    """The authors of the paragraphs of the document."""

    rules: dict[tuple[int, str], bool] = field(default_factory=dict)
    """The results of matches_edit_rule by the document id and the rule."""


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


def matches_edit_rule(d: DocInfo, rule: str, known: KnownAccess | None = None) -> bool:
    """
    Tell whether the current user has one of the listed rights or groups.

    :param d: The document whose rights are checked.
    :param rule: Names of rights and groups separated by commas.
    :param known: The results so far, if many paragraphs are checked.
    :return: Whether one of them matches. The owner matches always.
    """
    if known is not None:
        key = (d.id, rule)
        if key not in known.rules:
            known.rules[key] = matches_edit_rule(d, rule)
        return known.rules[key]
    if verify_ownership(d, require=False):
        return True
    rights, group_names = split_edit_rule(rule)
    if group_names and any(
        group.name in group_names
        for group in get_current_user_object().effective_groups
    ):
        return True
    return any(verify_access(d, right, require=False) for right in rights)


def can_see_history(d: DocInfo, user: User | None = None) -> bool:
    """
    Tell whether a user can see the earlier versions of a document.

    If parAuthorOnlyEdit limits the editing, those who can edit only their own
    paragraphs do not see the texts that others have deleted, nor who deleted them.

    :param d: The document.
    :param user: The user, or None for the current one.
    :return: False if the setting prevents it. The edit right is not checked here.
    """
    rule = d.document.get_settings().par_author_only_edit()
    if rule is None:
        return True
    user = user or get_current_user_object()
    if user.has_manage_access(d):
        return True
    rights, group_names = split_edit_rule(rule)
    if group_names and any(g.name in group_names for g in user.effective_groups):
        return True
    return any(user.has_access(d, right) for right in rights)


def verify_history_access(d: DocInfo) -> None:
    """
    Verify that the current user can see the earlier versions of a document.

    :param d: The document.
    :raises AccessDenied: If the user cannot edit the document or can edit only his
        own paragraphs.
    """
    verify_edit_access(d)
    if not can_see_history(d):
        raise AccessDenied(
            "Only users who can edit the paragraphs of others can see "
            "the history of this document."
        )


def is_par_author(par: DocParagraph, known: KnownAccess | None = None) -> bool | None:
    """
    Tell whether the current user has written or edited a paragraph.

    :param par: The paragraph.
    :param known: What is already known, if many paragraphs are checked.
    :return: Whether the user is an author, or None if no author is known.
    """
    if known is not None:
        infos = known.authors
    else:
        infos = par.doc.get_changelog(-1).get_authorinfo([par])
    authors = infos.get(par.get_id())
    if authors is None:
        return None
    return get_current_user_object().name in authors.usernames


def verify_par_edit_access(par: DocParagraph, known: KnownAccess | None = None) -> None:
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
    :param known: What is already known, if many paragraphs are checked.
    :raises AccessDenied: If the user cannot edit the paragraph.
    """
    d = par.doc.get_docinfo()
    own_rule = par.get_attr("edit")
    if matches_edit_rule(d, "owner" if own_rule is None else own_rule, known):
        return
    author_rule = par.doc.get_settings().par_author_only_edit()
    is_author = is_par_author(par, known) if author_rule is not None else None
    if is_author:
        return
    if own_rule is not None:
        rights = split_edit_rule(own_rule)[0] or [AccessType.owner]
        names = " or ".join(right.name for right in rights)
        raise AccessDenied(
            f"Only users with {names} access can edit this paragraph ({par.get_id()})."
        )
    if author_rule is not None and is_author is not None:
        if not matches_edit_rule(d, author_rule, known):
            raise AccessDenied(
                f"Only the author can edit this paragraph ({par.get_id()})."
            )
        return
    verify_edit_access(
        d,
        message=f"Only users with edit access can edit this paragraph ({par.get_id()}).",
    )


def denied_pars(pars: Iterable[DocParagraph]) -> dict[str, AccessDenied]:
    """
    Collect the paragraphs that the current user cannot edit.

    :param pars: The paragraphs.
    :return: The ids of the paragraphs and the reasons.
    """
    denied: dict[str, AccessDenied] = {}
    for par in pars:
        try:
            verify_par_edit_access(par)
        except AccessDenied as e:
            denied[par.get_id()] = e
    return denied


def touched_by_update(
    new_pars: Sequence[DocParagraph], old_pars: Sequence[DocParagraph]
) -> set[str]:
    """
    Tell which paragraphs Document.update writes or deletes.

    The update moves a paragraph by deleting and adding it. So this compares the ids
    in the same way as the update.

    :param new_pars: The new paragraphs, see Document.pars_for_update.
    :param old_pars: The original paragraphs.
    :return: The ids of the original paragraphs that do not stay as they are.
    """
    touched: set[str] = set()
    matcher = SequenceMatcher(
        None, [p.get_id() for p in old_pars], [p.get_id() for p in new_pars]
    )
    for tag, i1, i2, j1, j2 in matcher.get_opcodes():
        if tag == "equal":
            pairs = zip(old_pars[i1:i2], new_pars[j1:j2])
            touched.update(o.get_id() for o, n in pairs if n.is_different_from(o))
        else:
            touched.update(p.get_id() for p in old_pars[i1:i2])
    return touched


def verify_update_access(
    doc: Document,
    denied: dict[str, AccessDenied],
    text: str,
    original: str,
    strict_validation: bool = True,
) -> None:
    """
    Verify that an update of a document leaves the denied paragraphs as they are.

    :param doc: The document before the update.
    :param denied: The paragraphs that the user cannot edit, see denied_pars.
    :param text: The new text, as for Document.update.
    :param original: The original text, as for Document.update.
    :param strict_validation: As for Document.update.
    :raises AccessDenied: If the update would change, move or delete one of them.
    :raises ValidationException: If the new text has errors.
    """
    if not denied:
        return
    touched = touched_by_update(*doc.pars_for_update(text, original, strict_validation))
    for par_id, error in denied.items():
        if par_id in touched:
            raise error


def can_use_edit_buttons(par: DocParagraph, known: KnownAccess) -> bool:
    """
    Tell whether the edit and delete buttons in a paragraph are for the current user.

    The buttons follow the right to edit the paragraph. If nothing limits that, they
    are only for the authors and the teachers, not for all who can write messages.
    The browser has the same rule in canUseEditButtons.

    :param par: The paragraph.
    :param known: What is known of the page. The rules checked here are added to it.
    :return: Whether the user can use the buttons.
    """
    d = par.doc.get_docinfo()
    if not verify_edit_access(d, require=False):
        return False
    settings = par.doc.get_settings()
    if settings.par_author_only_edit() is None and par.get_attr("edit") is None:
        # The browser knows the authors only if they are shown.
        is_own = settings.show_authors() and is_par_author(par, known)
        return bool(is_own or verify_access(d, AccessType.teacher, require=False))
    try:
        verify_par_edit_access(par, known)
    except AccessDenied:
        return False
    return True


def pars_after_edit(
    pars: Iterable[DocParagraph],
    added: Sequence[DocParagraph] = (),
    removed: Collection[str] = (),
    before: str | None = None,
    after: str | None = None,
) -> list[DocParagraph]:
    """
    Give the paragraphs that a document would have after an edit.

    :param pars: The paragraphs now.
    :param added: The new paragraphs. Without before and after they replace the
        removed ones, or go to the end if nothing is removed.
    :param removed: The ids of the removed paragraphs.
    :param before: The id of the paragraph before which the new ones are added.
    :param after: The id of the paragraph after which the new ones are added.
    :return: The paragraphs after the edit.
    """
    result: list[DocParagraph] = []
    left = list(added)
    replaces = before is None and after is None
    for par in pars:
        par_id = par.get_id()
        if par_id == before or (replaces and par_id in removed):
            result += left
            left = []
        if par_id not in removed:
            result.append(par)
        if par_id == after:
            result += left
            left = []
    return result + left


def _settings_state(
    pars: Iterable[DocParagraph],
) -> tuple[int, list[tuple[str, dict[str, str]]]]:
    """
    Collect what the settings of a document depend on.

    :param pars: The paragraphs of the document.
    :return: The number of the settings paragraphs in the beginning, because only
        they are in use, and the text and the attributes of all settings
        paragraphs.
    """
    in_use = 0
    settings: list[tuple[str, dict[str, str]]] = []
    for index, par in enumerate(pars):
        if par.is_setting():
            if in_use == index:
                in_use += 1
            settings.append((par.get_markdown().strip(), dict(par.get_attrs())))
    return in_use, settings


def can_change_settings(doc: Document) -> bool:
    """
    Tell whether the current user can change the settings of a document.

    :param doc: The document. The user must have the right to edit it.
    :return: False if the setting parAuthorOnlyEdit prevents it.
    """
    rule = doc.get_settings().par_author_only_edit()
    return rule is None or matches_edit_rule(doc.get_docinfo(), rule)


def verify_settings_change(doc: Document, new_pars: Iterable[DocParagraph]) -> None:
    """
    Verify that the current user can change the settings as an edit would do.

    Only the setting parAuthorOnlyEdit limits this: without the limit any editor
    could remove the setting or add himself to it. The setting is read from the
    document as it is now, never from the new text.

    :param doc: The document before the edit.
    :param new_pars: All paragraphs of the document after the edit.
    :raises AccessDenied: If the settings change and the user cannot edit the
        paragraphs of others.
    """
    if can_change_settings(doc):
        return
    if _settings_state(doc.get_paragraphs()) != _settings_state(new_pars):
        raise AccessDenied(
            "Only users who can edit the paragraphs of others can change "
            "the settings of this document."
        )


def verify_settings_edit(
    doc: Document,
    added: Sequence[DocParagraph] = (),
    removed: Collection[str] = (),
    before: str | None = None,
    after: str | None = None,
) -> None:
    """
    Verify that the current user can change the settings by a partial edit.

    :param doc: The document before the edit.
    :param added: The new paragraphs, see pars_after_edit.
    :param removed: The ids of the removed paragraphs.
    :param before: The id of the paragraph before which the new ones are added.
    :param after: The id of the paragraph after which the new ones are added.
    :raises AccessDenied: If the settings change and the user cannot edit the
        paragraphs of others.
    """
    if doc.get_settings().par_author_only_edit() is None:
        return
    verify_settings_change(
        doc, pars_after_edit(doc.get_paragraphs(), added, removed, before, after)
    )
