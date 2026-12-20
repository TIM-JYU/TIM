"""Red TODO marker blocks for conflicts found while merging content into TIM
(ZIP import, the editors, another TIM).

A marker is a separate block placed right after the block it concerns. It
has the attributes tim_conflict=<block id> and tim_conflict_type=<type>.

So that a conflict can be resolved later with all versions at hand, content
markers also have the hashes of the versions in TIM's paragraph history:
tim_conflict_base=<Base version> when there was one, and
tim_conflict_kept=<version placed in the document by the merge>. The other
version of a block changed on both sides is in the marker text. Order
markers have tim_conflict_after, tim_conflict_here_after and
tim_conflict_base_after: the block before it in the ZIP, in TIM and in Base
("" if it was first). The merged blocks themselves are never modified.
"""

from __future__ import annotations

import re
from dataclasses import dataclass
from typing import Any

from timApp.document.conflict_notes import MERGE_NOTE_CLASS
from timApp.document.block_order_compare import OrderConflict
from timApp.document.documentwriter import DocumentWriter
from timApp.document.randutils import random_id

try:
    from flask_babel import gettext as _
except ImportError:  # pragma: no cover
    from gettext import gettext as _

_BACKTICKS_RE = re.compile(r"`{3,}")
_MD_PUNCTUATION_RE = re.compile(r"""([!"#$%&'()*+,\-./:;<=>?@\[\\\]^_`{|}~])""")
SNIPPET_LENGTH = 60

CONFLICT_ATTR = "tim_conflict"
CONFLICT_TYPE_ATTR = "tim_conflict_type"
CONFLICT_AFTER_ATTR = "tim_conflict_after"
CONFLICT_HERE_AFTER_ATTR = "tim_conflict_here_after"
CONFLICT_BASE_AFTER_ATTR = "tim_conflict_base_after"
CONFLICT_BASE_ATTR = "tim_conflict_base"
CONFLICT_KEPT_ATTR = "tim_conflict_kept"


@dataclass(frozen=True)
class MergeSides:
    """Names of the two sides of a merge, for marker texts.

    The names are written into the document, and a sync copies the markers to
    both folders. So the sides are named, when known, instead of being called
    "TIM" and "the ZIP", which would mean a different folder on each side.

    :param here: The importing side as a folder name, shown as code, or None.
    :param there: The side the ZIP came from as a folder name, or None.
    :param here_text: Plain text name of the importing side when here is
        None; default "TIM".
    :param there_text: Plain text name of the incoming side when there is
        None, such as "your editor"; default "the ZIP".
    :param hidden_id: ID of a block that the incoming side does not show,
        such as the block of a one-block editor; notes leave it out of the
        incoming version of that block.
    :param there_first: Whether conflict lines show the incoming version
        first, as the version of the user, as Git shows its own side first.
        Merges into TIM from elsewhere show the version of TIM first, which
        stays in force until the conflict is resolved.
    :param source: Where the incoming side came from, for the class of a
        block with a conflict (see source_class): "zip" for a ZIP of a
        person, such as from tim_sync, or the host of another TIM; None for
        an editor of this TIM.
    """

    here: str | None = None
    there: str | None = None
    here_text: str | None = None
    there_text: str | None = None
    hidden_id: str | None = None
    there_first: bool = False
    source: str | None = None

    def source_class(self) -> str | None:
        """Return the class that tells where a conflict came from, or None.

        It is a conflict class, so a save drops it with the conflict when the
        conflict is resolved. To keep it, a person deletes "conflict-" from
        it, such as tim-from-zip, which is no conflict class.

        :return: Such as tim-conflict-from-zip or
            tim-conflict-from-tim-jyu-fi.
        """
        if not self.source:
            return None
        name = re.sub(r"[^a-z0-9-]+", "-", self.source.lower()).strip("-")
        return f"tim-conflict-from-{name}" if name else None

    def here_name(self) -> str:
        """Return the Markdown name of the importing side."""
        if self.here:
            return _code(self.here)
        return self.here_text or _("TIM")

    def there_name(self) -> str:
        """Return the Markdown name of the side the ZIP came from."""
        if self.there:
            return _code(self.there)
        return self.there_text or _("the ZIP")


def _code(name: str) -> str:
    """Show a folder name as inline code, which needs no escaping inside."""
    return "`" + name.replace("`", "").replace("\n", " ") + "`"


def _t(message: str, **values: str) -> str:
    """Fill the %(name)s placeholders of an already translated message."""
    return message % values


# The messages are translated when a marker is built, in the language of the
# importing user. %(block)s is the description and link of the block the
# conflict concerns. It is named instead of called "the block above", because
# other blocks may later be added between the block and its marker.
def content_conflict_message(conflict_type: str, block: str, sides: MergeSides) -> str:
    """Return the text of a content conflict marker.

    :param conflict_type: both_changed, deleted_in_tim or deleted_in_zip.
    :param block: Description and link of the block.
    :param sides: Names of the sides.
    :return: Translated Markdown text.
    """
    here, there = sides.here_name(), sides.there_name()
    if conflict_type == "both_changed":
        return _t(
            _(
                "TODO: Conflict: the block %(block)s was changed on both sides. "
                "It now has the version of %(here)s; the version of %(there)s "
                "is below. Combine them, or keep one of them, and delete this note."
            ),
            block=block,
            here=here,
            there=there,
        )
    if conflict_type == "deleted_in_tim":
        return _t(
            _(
                "TODO: Conflict: the block %(block)s was deleted in %(here)s but "
                "changed in %(there)s, so it was restored. If it should be "
                "deleted, delete it and this note."
            ),
            block=block,
            here=here,
            there=there,
        )
    if conflict_type == "deleted_in_zip":
        return _t(
            _(
                "TODO: Conflict: the block %(block)s was deleted in %(there)s but "
                "changed in %(here)s, so it was kept. If it should be deleted, "
                "delete it and this note."
            ),
            block=block,
            here=here,
            there=there,
        )
    raise ValueError(f"Unknown conflict type {conflict_type!r}")


CONTENT_CONFLICT_TYPES = ("both_changed", "deleted_in_tim", "deleted_in_zip")


def _fence(text: str) -> str:
    """Wrap text in a code fence longer than any backtick fence inside it."""
    longest = max((len(m) for m in _BACKTICKS_RE.findall(text)), default=0)
    ticks = "`" * max(3, longest + 1)
    return f"{ticks}\n{text}\n{ticks}"


def _marker(
    block_id: str, conflict_type: str, md: str, **extra_attrs: str
) -> dict[str, Any]:
    """Build a marker block with a new ID and conflict attributes."""
    return {
        "id": random_id(),
        "md": md,
        "attrs": {
            CONFLICT_ATTR: block_id,
            CONFLICT_TYPE_ATTR: conflict_type,
            **extra_attrs,
            "classes": [MERGE_NOTE_CLASS],
        },
    }


def _escape_md(text: str) -> str:
    """Escape Markdown punctuation so that text is shown literally."""
    return _MD_PUNCTUATION_RE.sub(r"\\\1", text)


def describe_block(block: dict[str, Any] | None, block_id: str) -> str:
    """Return a short, Markdown-safe description of a block for marker texts.

    Plugins are described by their plugin name and task ID, because their
    first line rarely tells much. Other blocks are described by their first
    non-empty line without heading marks, shortened to SNIPPET_LENGTH.

    :param block: Block dictionary, or None if unknown.
    :param block_id: ID used when the block has no usable text.
    :return: Description, already escaped for Markdown.
    """
    attrs = (block or {}).get("attrs")
    attrs = attrs if isinstance(attrs, dict) else {}
    if attrs.get("plugin"):
        if attrs.get("taskId"):
            text = _t(
                _("plugin %(plugin)s, task %(task)s"),
                plugin=str(attrs["plugin"]),
                task=str(attrs["taskId"]),
            )
        else:
            text = _t(_("plugin %(plugin)s"), plugin=str(attrs["plugin"]))
        return _escape_md(text)
    if "settings" in attrs:
        return _("settings")
    md = str((block or {}).get("md") or "")
    line = next((row.strip() for row in md.splitlines() if row.strip()), "")
    line = line.lstrip("#").strip()
    if not line:
        return _escape_md(block_id)
    if len(line) > SNIPPET_LENGTH:
        line = line[: SNIPPET_LENGTH - 1].rstrip() + "\u2026"
    return f"\u201c{_escape_md(line)}\u201d"


def block_reference(block: dict[str, Any] | None, block_id: str) -> str:
    """Return the description of a block followed by a link to it.

    The link uses the paragraph ID, which TIM renders as the element ID, so
    the block it points to does not need to be modified.

    :param block: Block dictionary, or None if unknown.
    :param block_id: ID of the block.
    :return: Markdown text such as “Intro” ([go to block](#id)).
    """
    return f"{describe_block(block, block_id)} ([{_('go to block')}](#{block_id}))"


def missing_block_message(
    block: dict[str, Any] | None, block_id: str, sides: MergeSides = MergeSides()
) -> str:
    """Return the red TODO text for a block that is missing from the ZIP.

    The note is placed before the block, but other blocks may later be added
    between them. So the block is described and linked by its ID instead of
    being called the next block.

    :param block: The missing block, used for its description.
    :param block_id: ID of the missing block.
    :param sides: Names of the sides.
    :return: Markdown text of the note.
    """
    message = _t(
        _(
            "TODO: The block %(block)s is missing from %(there)s. If it should "
            "be deleted, delete it and this note."
        ),
        block=block_reference(block, block_id),
        there=sides.there_name(),
    )
    return f"[{message}]{{.red}}"


def build_content_conflict_block(
    conflict_type: str,
    block_id: str,
    incoming: dict[str, Any] | None = None,
    block: dict[str, Any] | None = None,
    sides: MergeSides = MergeSides(),
    base: dict[str, Any] | None = None,
) -> dict[str, Any]:
    """Build a red TODO block that is placed after a block with a content conflict.

    :param conflict_type: One of CONTENT_CONFLICT_TYPES.
    :param block_id: ID of the block the conflict concerns.
    :param incoming: Incoming block whose Markdown and attributes are shown, if any.
    :param block: The block placed in the document, used for its description
        and hash.
    :param sides: Names of the sides.
    :param base: The Base version of the block, for its hash.
    :return: Block dictionary with a new ID and conflict marker attributes.
    """
    message = content_conflict_message(
        conflict_type, block_reference(block, block_id), sides
    )
    md = f"[{message}]{{.red}}"
    if incoming is not None:
        # With its ID, so that keeping this version keeps the block ID.
        if sides.hidden_id is not None and incoming.get("id") == sides.hidden_id:
            incoming = {k: v for k, v in incoming.items() if k != "id"}
        source = DocumentWriter([incoming]).get_text()  # type: ignore[no-untyped-call]
        md += "\n\n" + _fence(source.strip("\n"))
    versions: dict[str, str] = {}
    for attr, version in ((CONFLICT_BASE_ATTR, base), (CONFLICT_KEPT_ATTR, block)):
        if version is not None and version.get("t"):
            versions[attr] = str(version["t"])
    return _marker(block_id, conflict_type, md, **versions)


def build_order_conflict_block(
    block_id: str,
    incoming_prev: str | None,
    prev_block: dict[str, Any] | None = None,
    block: dict[str, Any] | None = None,
    sides: MergeSides = MergeSides(),
    here_prev: str | None = None,
    base_prev: str | None = None,
) -> dict[str, Any]:
    """Build a red TODO block that is placed after a block with an order conflict.

    The text describes the moved block and the block that was before it in the
    ZIP, so both can be found even when a link does not scroll in a short
    document.

    :param block_id: ID of the block whose TIM position was kept.
    :param incoming_prev: ID of the block before it in the ZIP, or None if it was first.
    :param prev_block: The block with ID incoming_prev, used for its description.
    :param block: The moved block, used for its description.
    :param sides: Names of the sides.
    :param here_prev: ID of the block before it in TIM, or None if first.
    :param base_prev: ID of the block before it in Base, or None if first.
    :return: Block dictionary with a new ID and conflict marker attributes.
    """
    if incoming_prev:
        position = _t(
            _("after the block %(block)s"),
            block=block_reference(prev_block, incoming_prev),
        )
    else:
        position = _("at the beginning of the document")
    message = _t(
        _(
            "TODO: Conflict: the block %(block)s was moved on both sides. It is "
            "now where it is in %(here)s; in %(there)s it was %(position)s. Move "
            "it if needed and delete this note."
        ),
        block=block_reference(block, block_id),
        here=sides.here_name(),
        there=sides.there_name(),
        position=position,
    )
    md = f"[{message}]{{.red}}"
    return _marker(
        block_id,
        "order",
        md,
        **{
            CONFLICT_AFTER_ATTR: incoming_prev or "",
            CONFLICT_HERE_AFTER_ATTR: here_prev or "",
            CONFLICT_BASE_AFTER_ATTR: base_prev or "",
        },
    )


def content_conflict_type(entry: dict[str, Any]) -> str | None:
    """Return which conflict marker a merge entry needs, or None if it needs none.

    :param entry: Entry from BlockMergeResult.entries.
    :return: One of CONTENT_CONFLICT_TYPES or None.
    """
    if not entry.get("conflict") or entry.get("block") is None:
        return None
    states = entry.get("states") or {}
    tim_state, incoming_state = states.get("tim"), states.get("incoming")
    if tim_state == 2 and incoming_state == 2:
        return "both_changed"
    if tim_state == 0 and incoming_state == 2:
        return "deleted_in_tim"
    if tim_state == 2 and incoming_state == 0:
        return "deleted_in_zip"
    return None


def build_content_conflict_blocks(
    entries: list[dict[str, Any]],
    incoming_by_id: dict[str, dict[str, Any]],
    sides: MergeSides = MergeSides(),
) -> list[dict[str, Any]]:
    """Build marker blocks for all content conflicts of a merge.

    :param entries: Entries from BlockMergeResult.entries.
    :param incoming_by_id: Incoming blocks by ID.
    :param sides: Names of the sides.
    :return: Marker blocks.
    """
    markers = []
    for entry in entries:
        conflict_type = content_conflict_type(entry)
        if conflict_type is None:
            continue
        block_id = str(entry["id"])
        incoming = (
            incoming_by_id.get(block_id) if conflict_type == "both_changed" else None
        )
        base = (entry.get("blocks") or {}).get("base")
        markers.append(
            build_content_conflict_block(
                conflict_type, block_id, incoming, entry.get("block"), sides, base
            )
        )
    return markers


def build_order_conflict_blocks(
    order_conflicts: list[OrderConflict],
    blocks_by_id: dict[str, dict[str, Any]] | None = None,
    sides: MergeSides = MergeSides(),
) -> list[dict[str, Any]]:
    """Build marker blocks for all order conflicts of a merge.

    :param order_conflicts: Conflicts from merge_block_order.
    :param blocks_by_id: Merged blocks by ID, used to describe the moved block
        and its ZIP position.
    :param sides: Names of the sides.
    :return: Marker blocks.
    """
    blocks_by_id = blocks_by_id or {}
    markers = []
    for c in order_conflicts:
        prev = c["incoming_prev"]
        markers.append(
            build_order_conflict_block(
                c["id"],
                prev,
                blocks_by_id.get(prev) if prev else None,
                blocks_by_id.get(c["id"]),
                sides,
                c.get("tim_prev"),
                c.get("base_prev"),
            )
        )
    return markers


def _marker_key(block: dict[str, Any]) -> tuple[str, str, str] | None:
    """Return the identity of a marker block, or None if it is not a marker.

    Order markers are identified by the block and its ZIP predecessor, and
    content markers by the ZIP version they show (empty if they show none).
    The descriptions of the blocks in the text are not part of the identity,
    so editing a described block does not create a new marker.

    :param block: Block dictionary.
    :return: Tuple of (block ID, conflict type, predecessor ID or ZIP version).
    """
    attrs = block.get("attrs")
    if not isinstance(attrs, dict) or not attrs.get(CONFLICT_ATTR):
        return None
    conflict_type = str(attrs.get(CONFLICT_TYPE_ATTR) or "")
    if conflict_type == "order":
        detail = str(attrs.get(CONFLICT_AFTER_ATTR) or "")
    else:
        # The ZIP version is the code fence after the message paragraph.
        md = str(block.get("md") or "").strip()
        detail = md.split("\n\n", 1)[1] if "\n\n" in md else ""
    return str(attrs[CONFLICT_ATTR]), conflict_type, detail


def insert_conflict_markers(
    ordered_blocks: list[dict[str, Any]],
    markers: list[dict[str, Any]],
) -> tuple[list[dict[str, Any]], list[dict[str, Any]]]:
    """Insert marker blocks right after the blocks they concern.

    A marker is skipped if an identical marker for the same block is already
    among ordered_blocks, so importing the same ZIP twice does not duplicate
    markers.

    :param ordered_blocks: Merged blocks in final order.
    :param markers: Marker blocks to insert.
    :return: Tuple of (blocks with markers, markers that were inserted).
    """
    existing = {key for b in ordered_blocks if (key := _marker_key(b)) is not None}
    markers_after: dict[str, list[dict[str, Any]]] = {}
    inserted: list[dict[str, Any]] = []
    for marker in markers:
        key = _marker_key(marker)
        if key is None or key in existing:
            continue
        existing.add(key)
        markers_after.setdefault(key[0], []).append(marker)
        inserted.append(marker)

    result: list[dict[str, Any]] = []
    for block in ordered_blocks:
        result.append(block)
        result.extend(markers_after.get(str(block.get("id") or ""), []))
    return result, inserted
