from collections import defaultdict
from collections.abc import Iterator
from typing import TYPE_CHECKING, Union, cast

from sqlalchemy import select

from timApp.document.changelogentry import (
    ChangelogEntry,
    OperationType,
    RestoreOperation,
)
from timApp.document.docparagraph import DocParagraph
from timApp.document.version import Version
from timApp.timdb.sqa import run_sql

if TYPE_CHECKING:
    from timApp.user.user import User
    from timApp.user.usergroup import UserGroup


def get_author_str(u: Union["User", "UserGroup"], es: list[ChangelogEntry]):
    display_name = u.pretty_full_name
    num_changes = len(es)
    return display_name if num_changes <= 1 else f"{display_name} ({num_changes} edits)"


class AuthorInfo:
    def __init__(
        self,
        user_map: dict[int, Union["User", "UserGroup"]],
        entries: dict[int, list[ChangelogEntry]],
        hide: bool = False,
    ) -> None:
        self.is_teacher = False
        self.authors: dict[Union["User", "UserGroup"], list[ChangelogEntry]] = {}
        for k, v in entries.items():
            self.authors[user_map[k]] = v
        self.hide = hide

    @property
    def display_name(self):
        return "; ".join(get_author_str(u, es) for u, es in self.authors.items())

    @property
    def usernames(self) -> list[str]:
        """
        The names of the users (or groups) that have edited the paragraph.

        :return: The names.
        """
        return [str(u.name) for u in self.authors]

    @property
    def username_list(self) -> str:
        """
        The names of the authors as text for the HTML of the paragraph.

        :return: The names separated by commas. Use usernames for comparing names.
        """
        return ",".join(self.usernames)

    @property
    def writer(self) -> Union["User", "UserGroup"]:
        """
        The one who wrote the paragraph first.

        :return: The user or the group.
        """
        return min(self.authors, key=lambda u: min(e.version for e in self.authors[u]))

    @property
    def deleter(self) -> Union["User", "UserGroup", None]:
        """
        The one who deleted the paragraph, if it is a mark of a deleted one.

        Leaving the mark is the last edit of the paragraph.

        :return: The user or the group, or None if the writer did it.
        """
        last = max(self.authors, key=lambda u: max(e.version for e in self.authors[u]))
        return None if last == self.writer else last

    @property
    def time(self):
        return max(entries[-1].time for entries in self.authors.values())


class Changelog:
    def __init__(self) -> None:
        self.entries: list[ChangelogEntry] = []
        self.num_saves = 0
        """The number of the saves that have not been undone."""
        self._returned_to: Version | None = None

    def append(self, entry: ChangelogEntry) -> None:
        """
        Add an entry that is older than the earlier ones.

        :param entry: The entry. It is marked as undone if the document was later
            returned to a version before it.
        """
        entry.undone = (
            self._returned_to is not None and entry.version > self._returned_to
        )
        entry.same_save = bool(self.entries) and entry.is_same_save(self.entries[-1])
        if not entry.undone:
            if isinstance(entry.op, RestoreOperation):
                self._returned_to = entry.op.version
            if not entry.same_save:
                self.num_saves += 1
        self.entries.append(entry)

    def to_json(self):
        return self.entries

    def authoring_entries(self, par_ids: set[str]) -> Iterator[ChangelogEntry]:
        """
        Get the entries that make their users authors of paragraphs.

        Deleting a paragraph does not make anyone an author of it, nor does adding it
        back as it was. So moving a paragraph or restoring a document from its history
        keeps the authors.

        When the whole document was returned to a version, the changes between it and
        the return do not count, as the text has nothing of them.

        :param par_ids: The ids of the paragraphs.
        :return: The entries from the newest to the oldest.
        """
        added: dict[str, ChangelogEntry] = {}
        added_after_return: set[str] = set()
        for e in self.entries:
            if isinstance(e.op, RestoreOperation):
                if not e.undone:
                    # These were not in the returned version.
                    added_after_return.update(added)
                continue
            if e.par_id not in par_ids:
                continue
            if e.undone and e.par_id not in added_after_return:
                continue
            is_delete = e.op.op == OperationType.Delete
            later = added.pop(e.par_id, None)
            if later and not (
                is_delete and e.par_hash is not None and e.par_hash == later.par_hash
            ):
                yield later
            if e.op.op in (OperationType.Add, OperationType.Insert):
                added[e.par_id] = e
            elif not is_delete:
                yield e
        yield from added.values()

    def get_authorinfo(self, pars: list[DocParagraph]) -> dict[str, AuthorInfo]:
        usergroup_ids = set()
        par_ids = {p.get_id() for p in pars}
        par_author_map = {}
        if not par_ids:
            return par_author_map
        par_entry_map: dict[str, dict[int, list[ChangelogEntry]]] = defaultdict(
            lambda: defaultdict(list)
        )
        ug_obj_map = {}
        for e in self.authoring_entries(par_ids):
            usergroup_ids.add(e.group_id)
            par_entry_map[e.par_id][e.group_id].append(e)
        # user = timApp.user.user.User
        # user_group = timApp.user.usergroup.UserGroup
        """
        result = run_sql(
            select(user_group, user)
            .select_from(user_group)
            .filter(user_group.id.in_(usergroup_ids))
            .outerjoin(user, user.name == user_group.name)
        ).all()  # type: List[Tuple[UserGroup, Optional[User]]]
        """
        # Lazy import tänne funktioiden sisään ajonaikaa varten
        from timApp.user.user import User
        from timApp.user.usergroup import UserGroup

        result = cast(
            list[tuple[UserGroup, User | None]],
            run_sql(
                select(UserGroup, User)
                .select_from(UserGroup)
                .filter(UserGroup.id.in_(usergroup_ids))
                .outerjoin(User, User.name == UserGroup.name)
            )
            .tuples()
            .all(),
        )

        for ug, u in result:
            ug_obj_map[ug.id] = u or ug
        for i in par_ids:
            entry = par_entry_map.get(i)
            if not entry:
                continue
            par_author_map[i] = AuthorInfo(ug_obj_map, par_entry_map[i])

        return par_author_map
