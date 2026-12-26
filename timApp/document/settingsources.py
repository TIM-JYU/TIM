"""
Keeps track of the blocks that the settings of a document come from.

The settings of a document are merged from the settings blocks of its
preambles and of the document itself, after which the values no longer tell
where they came from. When YamlBlock has sources, merging the settings also
merges the sources by the same rules, so they always agree with the values.
"""
from __future__ import annotations

from dataclasses import dataclass, field, replace


@dataclass(frozen=True)
class BlockRef:
    """Identifies a block of a document."""

    doc_id: int
    par_id: str


@dataclass(frozen=True)
class SettingSource:
    """The settings block that has a value."""

    block: BlockRef
    """The block that has the text of the setting."""
    via: BlockRef | None = None
    """The block that refers to the block, if the settings came through a reference."""


@dataclass(frozen=True)
class SettingDefinition:
    """One definition of a setting in some settings block."""

    source: SettingSource
    value: object
    """The value that the block gives, before merging."""
    effective: bool = True
    """Whether the definition affects the final value of the setting."""


@dataclass
class SettingSources:
    """The definitions of a setting and of the settings inside it."""

    definitions: list[SettingDefinition] = field(default_factory=list)
    """All the definitions in the order of merging, also those not in effect."""
    children: dict[object, SettingSources] = field(default_factory=dict)
    """The sources of the values, if the setting is a dictionary."""

    @staticmethod
    def of_value(value: object, source: SettingSource) -> SettingSources:
        """
        Creates the sources of a value that comes from one block.

        :param value: The value of the setting.
        :param source: Where the value comes from.
        :return: The sources of the value and of the values inside it.
        """
        children = (
            {k: SettingSources.of_value(v, source) for k, v in value.items()}
            if isinstance(value, dict)
            else {}
        )
        return SettingSources([SettingDefinition(source, value)], children)

    def copy(self) -> SettingSources:
        """
        Copies the sources, so that merging to the copy keeps the original.

        :return: The copy. The definitions are shared, as they never change.
        """
        return SettingSources(
            list(self.definitions), {k: c.copy() for k, c in self.children.items()}
        )

    def child(self, key: object) -> SettingSources:
        """
        Gets the sources of a value inside this one, adding them if missing.

        :param key: The key of the value.
        :return: The sources of the value.
        """
        return self.children.setdefault(key, SettingSources())

    def disable(self) -> None:
        """Marks that none of the definitions is in effect."""
        self.definitions = [replace(d, effective=False) for d in self.definitions]
        for c in self.children.values():
            c.disable()

    def add(self, other: SettingSources) -> None:
        """
        Adds the definitions of the other sources after the ones here.

        :param other: The sources to add. They are not changed.
        """
        self.definitions += other.definitions
        for key, c in other.children.items():
            self.child(key).add(c)

    def replace_with(self, other: SettingSources) -> None:
        """
        Adds the other sources so that they override the ones here.

        :param other: The sources to add. They are not changed.
        """
        self.disable()
        self.add(other)

    def add_overridden(self, other: SettingSources) -> None:
        """
        Adds the other sources so that the ones here stay in effect.

        :param other: The sources to add. They are not changed.
        """
        overridden = other.copy()
        overridden.disable()
        self.add(overridden)
