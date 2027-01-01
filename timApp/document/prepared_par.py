from __future__ import annotations

from dataclasses import dataclass, field
from typing import TYPE_CHECKING, Any

from timApp.document.par_basic_data import ParBasicData

if TYPE_CHECKING:
    from timApp.document.areainfo import AreaBoundary
    from timApp.document.changelog import AuthorInfo
    from timApp.note.notes import UserNoteAndUser
    from timApp.readmark.readmarkcollection import ReadMarkCollection

NEEDS_ANGULAR_ATTRS = ("plugin", "defaultplugin", "gamification")


@dataclass
class ButtonGroup:
    """What the setting edit_buttons gives to a paragraph on the page."""

    level: int
    """How much the paragraph is indented: 0 if it is not a reply."""

    is_deleted: bool
    """Whether the paragraph is a mark of a deleted one."""

    buttons: list[tuple[str, str]] = field(default_factory=list)
    """The classes and the texts of the buttons that the user can use."""


@dataclass
class PreparedPar:
    """Represents a "prepared" paragraph that is ready to be rendered (e.g. to HTML)."""

    data: ParBasicData
    target: ParBasicData | None
    output: str
    html_class: str
    from_preamble: str | None
    authorinfo: AuthorInfo | None = None
    status: ReadMarkCollection | None = None
    notes: list[UserNoteAndUser] | None = None
    areainfo: AreaBoundary | None = None
    plugin_htmls: dict[str, str] | None = None
    hide_edit_buttons: bool = False
    """Whether the buttons in the text that edit or delete the paragraph do nothing for
    the user."""
    button_group: ButtonGroup | None = None
    """What the setting edit_buttons gives to the paragraph."""

    @property
    def target_data(self) -> ParBasicData:
        return self.target or self.data

    @property
    def id(self) -> str:
        return self.data.id

    @property
    def doc_id(self) -> int:
        return self.data.doc_id

    @property
    def hash(self) -> str:
        return self.data.hash

    @property
    def attrs(self) -> dict[str, Any]:
        return self.data.attrs

    @property
    def md(self) -> str:
        return self.data.md

    @property
    def attrs_str(self) -> str:
        return self.data.attrs_str

    @property
    def is_setting(self) -> bool:
        return self.data.attrs.get("settings") is not None

    @property
    def needs_angular(self) -> bool:
        attrs = self.target_data.attrs
        return any(attrs.get(x) for x in NEEDS_ANGULAR_ATTRS)

    @property
    def class_str(self) -> str:
        # TODO: Do this in a more type-safe way (attrs is a string dict)
        classes: list[str] = self.attrs.get("classes", [])
        # Merge translation block classes with the original classes
        if self.attrs.get("r") == "tr":
            classes = list({*classes, *self.target_data.attrs.get("classes", [])})
        return " ".join(classes)
