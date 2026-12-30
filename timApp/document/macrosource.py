"""Finds the settings blocks that define a macro."""
from __future__ import annotations

import re
from dataclasses import dataclass, replace

from timApp.document.docentry import DocEntry
from timApp.document.docinfo import DocInfo
from timApp.document.document import Document
from timApp.document.macroinfo import MacroInfo
from timApp.document.settingsources import (
    BlockRef,
    SettingDefinition,
    SettingSources,
)
from timApp.timdb.exceptions import TimDbException
from timApp.user.user import User
from timApp.util.utils import get_alias

KEYED_SETTINGS = (
    "macros",
    "globalmacros",
    "texmacros",
    "urlmacros",
    "rndmacros",
    "charmacros",
)
"""The settings whose keys are names of macros."""

CODE_MACROS = ("ADDFOREVERY", "CADDFOREVERY")
"""The global macros whose text can define macros with macro and set tags."""

# Names that MacroInfo adds in __post_init__ and get_user_specific_macros.
_OTHER_BUILTINS = {"host", "last_referrers"}
_DOC_BUILTINS = {"docid", "docpath", "docdir", "doclang", "doctitle", "docname"}


@dataclass(frozen=True)
class MacroSource:
    """A definition of a macro, as the macroSource route returns it."""

    doc_id: int
    par_id: str
    kind: str
    """The setting that has the macro, as macros or globalmacros.ADDFOREVERY."""
    effective: bool
    """Whether the definition is in effect among those of the same kind."""
    can_edit: bool
    path: str | None
    """The path of the document, or None if the user may not know it."""
    url: str | None
    line: int | None
    """The line of the definition in the text of the block, if found."""
    via: BlockRef | None
    """The block whose reference brought the settings, if any."""


def is_builtin_macro(name: str) -> bool:
    """
    Tells whether TIM itself defines the macro in every document.

    :param name: The name of the macro.
    :return: True if the macro needs no settings.
    """
    return (
        name in _OTHER_BUILTINS
        or name in _DOC_BUILTINS
        or name in MacroInfo.get_user_preserving_macros_def()
    )


def code_definition(name: str) -> re.Pattern[str]:
    """
    Makes the pattern of a macro or set tag that defines the name.

    :param name: The name of the macro.
    :return: The pattern. A set tag may have several names.
    """
    n = re.escape(name)
    return re.compile(
        rf"{{%[-+]?\s*(?:macro\s+{n}\s*\(|set\s+(?:\w+\s*,\s*)*{n}\s*(?:[,=|]|[-+]?%}}))"
    )


def _key_definition(name: str) -> re.Pattern[str]:
    """
    Makes the pattern of a YAML line that has the key.

    :param name: The key.
    :return: The pattern, for one line.
    """
    n = re.escape(name)
    return re.compile(rf"""(?:^|[{{,])\s*(["']?){n}\1\s*:""")


def _find_line(md: str, kind: str, name: str) -> int | None:
    """
    Finds the line that defines the macro in the text of a settings block.

    :param md: The text of the block.
    :param kind: The setting that has the macro.
    :param name: The name of the macro.
    :return: The number of the line from 1, or None if it was not found, as
        when recursive settings make up the name.
    """
    lines = md.split("\n")
    section, _, code_macro = kind.partition(".")
    if code_macro:
        matches = list(code_definition(name).finditer(md))
        return md.count("\n", 0, matches[-1].start()) + 1 if matches else None
    start = next(
        (i for i, line in enumerate(lines) if _key_definition(section).search(line)), 0
    )
    if section == "fieldmacros":
        pattern = re.compile(rf"(?<!\w){re.escape(name)}(?!\w)")
    else:
        # The last part of the name of a value inside a macro.
        pattern = _key_definition(name)
    for i in range(start, len(lines)):
        if pattern.search(lines[i]):
            return i + 1
    return None


def _definitions(
    sources: SettingSources, name: str
) -> list[tuple[str, str, SettingDefinition]]:
    """
    Finds the definitions of a macro from the sources of the settings.

    :param sources: The sources of all the settings of the document.
    :param name: The name of the macro, or macro.key.
    :return: The setting that has the macro, the key found and the definition.
    """
    result = []
    for kind in KEYED_SETTINGS:
        section = sources.children.get(kind)
        if section is None:
            continue
        key = name
        node = section.children.get(name)
        if node is None:
            # As much of macro.key.key as there is; the rest may be a method.
            node = section
            for part in name.split("."):
                child = node.children.get(part)
                if child is None:
                    break
                node, key = child, part
            if node is section:
                continue
        result += [(kind, key, d) for d in node.definitions]

    first_name = name.split(".")[0]
    fields = sources.children.get("fieldmacros")
    for d in fields.definitions if fields else []:
        names = d.value if isinstance(d.value, list) else []
        for f in names:
            target, _, alias = str(f).partition("=")
            if first_name == (alias.strip() or get_alias(target)):
                result.append(("fieldmacros", first_name, d))
                break

    pattern = code_definition(first_name)
    global_macros = sources.children.get("globalmacros") or SettingSources()
    for code_macro in CODE_MACROS:
        code = global_macros.children.get(code_macro)
        found = [
            d
            for d in (code.definitions if code else [])
            if pattern.search(str(d.value))
        ]
        # The texts are run one after another, so the last definition stays.
        last = max((i for i, d in enumerate(found) if d.effective), default=-1)
        result += [
            (f"globalmacros.{code_macro}", first_name, replace(d, effective=i == last))
            for i, d in enumerate(found)
        ]
    return result


def get_setting_sources(d: DocInfo) -> SettingSources:
    """
    Gets the sources of all the settings of a document.

    :param d: The document.
    :return: The sources, for find_macro_sources.
    """
    yaml_block = d.document.get_settings_with_sources().get_yaml_block()
    return yaml_block.sources or SettingSources()


def find_macro_sources(
    d: DocInfo, name: str, user: User, sources: SettingSources | None = None
) -> list[MacroSource]:
    """
    Finds the settings blocks that define a macro that a document can use.

    :param d: The document that uses the macro.
    :param name: The name of the macro; a value inside it as macro.key.
    :param user: The user who asks.
    :param sources: The sources of the settings, if they are already known.
    :return: The definitions, those in effect first and the latest first.
    """
    if sources is None:
        sources = get_setting_sources(d)
    known_docs = {d.id, *(p.id for p in d.get_preamble_docs())}
    result = []
    for kind, key, definition in _definitions(sources, name.strip()):
        block = definition.source.block
        source_doc = DocEntry.find_by_id(block.doc_id)
        can_view = source_doc is not None and bool(user.has_view_access(source_doc))
        # Others see the paths of the preambles of the document anyway, but a
        # reference must not tell the path of any document.
        path = (
            source_doc.path
            if source_doc and (can_view or block.doc_id in known_docs)
            else None
        )
        line = None
        if can_view:
            try:
                par = Document(block.doc_id).get_paragraph(block.par_id)
                # The text as the editor shows it, for moving the cursor there.
                line = _find_line(par.get_exported_markdown(), kind, key)
            except TimDbException:
                pass
        result.append(
            MacroSource(
                doc_id=block.doc_id,
                par_id=block.par_id,
                kind=kind,
                effective=definition.effective,
                can_edit=source_doc is not None
                and bool(user.has_edit_access(source_doc)),
                path=path,
                url=f"/view/{path}#{block.par_id}" if path else None,
                line=line,
                via=definition.source.via,
            )
        )
    result.reverse()
    result.sort(key=lambda s: not s.effective)
    return result
