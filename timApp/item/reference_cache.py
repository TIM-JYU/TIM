"""Remember which files the documents refer to, for the exports of folders.

To find the files, the macros of every block that may refer to one must be
expanded, which takes most of the time of an export when the preambles have
large macros. The result depends on the text of the blocks and on the settings
and macros in effect, preambles included, so it is kept with a digest of them
and used as long as the digest is the same.

A block can also use something that the digest does not have, such as random
numbers, the time or the path of another document. The references of such a
block are not kept: it is expanded every time, but the other blocks are not.

There is one small file for each document. The files can be deleted at any time.
"""

import hashlib
import json
import os
import re
from pathlib import Path
from typing import Any, Callable, NamedTuple

from timApp.document.docparagraph import DocParagraph
from timApp.document.docsettings import DocSettings
from timApp.document.macroinfo import MacroInfo
from timApp.timdb.dbaccess import get_files_path

# Change this when the way in which the references are found changes.
CACHE_VERSION = 1

# Jinja filters whose result depends on more than their arguments. Those that
# depend on the user, such as belongs, give always the same without a user.
OUTSIDE_FILTERS = (
    "docid",
    "docpath",
    "docsetting",
    "m2w",
    "now",
    "random",
    "shuffle",
    "w2date",
)
# The macros of CADDFOREVERY may have been evaluated before in the request, so
# the calls that they made cannot be watched: they are looked for in the text.
OUTSIDE_NAMES = re.compile(rf"\b(?:{'|'.join(OUTSIDE_FILTERS)})\b")
# Macros that differ each time: the pages that the user visited last, and the
# seed of random macros. The random macros are in the settings.
CHANGING_MACROS = {"last_referrers", "seed"}


class FileReferences(NamedTuple):
    """The references of blocks to files, as they are in the expanded text."""

    by_path: list[tuple[str, str, str]]
    """Host or an empty text, path of a document and file name."""

    by_id: list[tuple[str, str, str]]
    """Host or an empty text, id of the file and file name."""


class Dependencies(NamedTuple):
    """What the references of the blocks of a document depend on."""

    key: str
    """Digest of the blocks, settings and macros."""

    changing: set[str]
    """Ids of the blocks that must be expanded every time."""


def find_dependencies(
    pars: list[tuple[DocParagraph, bool]], settings: DocSettings, macroinfo: MacroInfo
) -> Dependencies | None:
    """Tell what the references of a document depend on.

    :param pars: The blocks to expand, and whether the text of each is YAML.
    :param settings: Settings of the document, preambles included.
    :param macroinfo: The macros that the blocks are expanded with.
    :return: The dependencies, or None if nothing can be remembered.
    """
    values: dict[str, Any] = settings.get_yaml_block().values
    global_macros = settings.get_globalmacros()
    if isinstance(global_macros, dict) and OUTSIDE_NAMES.search(
        str(global_macros.get("CADDFOREVERY", ""))
    ):
        return None
    # An empty setting gives None.
    random_macros = settings.rndmacros() or {}
    names = CHANGING_MACROS | set(random_macros)
    names |= {n.strip() for n in str(random_macros.get("rndnames", "")).split(",")}
    names.discard("")
    uses_changing = re.compile(rf"\b(?:{'|'.join(map(re.escape, sorted(names)))})\b")
    current: dict[str, Any] = macroinfo.get_macros()
    macros = {k: v for k, v in current.items() if k not in names}
    others = {k: v for k, v in values.items() if k != settings.rndmacros_key}
    try:
        # The order of the keys is that of the YAML, which may matter.
        context = json.dumps([others, macros], default=repr)
        if uses_changing.search(context):
            # Any block may get a changing value through another macro.
            return None
        blocks = [
            [par.get_id(), par.get_markdown(), par.get_attrs(), is_yaml]
            for par, is_yaml in pars
        ]
        text = json.dumps([CACHE_VERSION, blocks, random_macros], default=repr)
    except (TypeError, ValueError):
        return None
    return Dependencies(
        hashlib.sha1((context + text).encode()).hexdigest(),
        {
            par.get_id()
            for par, _is_yaml in pars
            if par.get_attr("rnd") is not None
            or par.get_attr("rndnames") is not None
            or uses_changing.search(par.get_markdown())
        },
    )


def watch_filters(macroinfo: MacroInfo) -> Callable[[], bool]:
    """Watch whether the macros ask for something that the digest does not have.

    :param macroinfo: The macros; the filters of its environment are replaced.
    :return: Tells whether such a filter has been called after the last question.
    """
    called = False
    env = macroinfo.jinja_env
    filters = env.filters

    def watched(original: Callable[..., Any]) -> Callable[..., Any]:
        """Make a filter that does the same as the original and notes the call.

        :param original: The filter.
        :return: The new filter.
        """

        def call(*args: Any, **kwargs: Any) -> Any:
            """Note the call and call the original filter.

            :param args: Arguments of the filter.
            :param kwargs: Keyword arguments of the filter.
            :return: The result of the filter.
            """
            nonlocal called
            called = True
            return original(*args, **kwargs)

        # Jinja reads from the attributes whether to give the context.
        call.__dict__.update(getattr(original, "__dict__", {}))
        return call

    for name in OUTSIDE_FILTERS:
        if name in filters:
            filters[name] = watched(filters[name])

    def was_called() -> bool:
        """Tell whether a watched filter was called, and forget it.

        :return: True if one was called after the last question.
        """
        nonlocal called
        result, called = called, False
        if result:
            # Jinja may have called the filter when it compiled the text. The
            # next block with the same text must call it too.
            env.forget_compiled()
        return result

    return was_called


def _cache_file(doc_id: int) -> Path:
    """Return the file that has the remembered references of a document.

    :param doc_id: ID of the document.
    :return: The path; the file may not exist.
    """
    return get_files_path() / "reference-cache" / str(doc_id)


def read_references(doc_id: int, key: str) -> dict[str, FileReferences]:
    """Return the remembered references of a document if they are still valid.

    :param doc_id: ID of the document.
    :param key: The digest of its dependencies.
    :return: The references by the id of the block; a block that is missing
        must be expanded.
    """
    try:
        data = json.loads(_cache_file(doc_id).read_text(encoding="utf-8"))
        if data["key"] != key:
            return {}
        return {
            par_id: FileReferences(
                [(host, path, name) for host, path, name in by_path],
                [(host, file_id, name) for host, file_id, name in by_id],
            )
            for par_id, (by_path, by_id) in data["blocks"].items()
        }
    except (OSError, ValueError, KeyError, TypeError, AttributeError):
        return {}


def save_references(doc_id: int, key: str, blocks: dict[str, FileReferences]) -> None:
    """Remember the references of a document in place of the earlier ones.

    :param doc_id: ID of the document.
    :param key: The digest of its dependencies.
    :param blocks: The references by the id of the block.
    """
    path = _cache_file(doc_id)
    try:
        path.parent.mkdir(parents=True, exist_ok=True)
        # Written whole under another name, so that another worker never
        # reads half of it.
        part = path.with_name(f"{path.name}.{os.getpid()}.part")
        part.write_text(json.dumps({"key": key, "blocks": blocks}), encoding="utf-8")
        os.replace(part, path)
    except OSError:
        # Without the file, the references are found again next time.
        pass
