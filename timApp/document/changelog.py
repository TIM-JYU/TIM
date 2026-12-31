from collections import defaultdict
from typing import TYPE_CHECKING, Union, cast

from sqlalchemy import select

from timApp.document.changelogentry import ChangelogEntry
from timApp.document.docparagraph import DocParagraph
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
        self.is_own = False
        """Whether the user who views the page is one of the authors."""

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
    def time(self):
        return max(entries[-1].time for entries in self.authors.values())


class Changelog:
    def __init__(self) -> None:
        self.entries: list[ChangelogEntry] = []

    def append(self, entry: ChangelogEntry):
        self.entries.append(entry)

    def to_json(self):
        return self.entries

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
        for e in self.entries:
            if e.par_id in par_ids:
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
