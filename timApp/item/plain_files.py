"""Documents that are pure text files in a ZIP, such as scripts and logs.

TIM adds attributes such as ids to the text of its documents, which would
break a script or a JSON file. The document of such a file has a settings
block and one code block, whose content is the file:

    ``` {settings="" id="..."}
    textplain: true
    plainfile: true
    ```

    ```json {nomacros="true" id="..."}
    the content of the file
    ```

The language after the fence colours the text on the page. A new document gets
it from the extension of the file; it can be changed or removed in TIM.

The setting plainfile affects only ZIP files, and through them tim_sync and
the transfers between TIMs: the ZIP has only the content of the code block.
The rest of the document, with the ids, is in the metadata of the ZIP as a
template. An import puts the content back into the template, and after that
the document is merged like any other. As all the content is in one block,
which keeps its id, the lines of the file are merged one by one.

A document that has anything else, such as another block added in TIM, is an
ordinary document also in a ZIP, so nothing is lost.
"""

import json
import re
from pathlib import PurePosixPath
from typing import Any

from timApp.document.documentparser import DocumentParser
from timApp.document.documentwriter import DocumentWriter
from timApp.document.yamlblock import YamlBlock

PLAIN_FILE_KEY = "plainfile"
# The value of the setting for a file with Windows line ends; otherwise true.
CRLF_VALUE = "crlf"
# The metadata key of the document without the content of the file.
PLAIN_TEMPLATE_KEY = "plain_template"
# A larger new file is an attachment, because it would be slow as one block.
MAX_PLAIN_FILE_SIZE = 200_000
# A larger new file gets no language: with colours, the HTML of a page is about
# ten times as large, and 200 kB of JSON would be 70 000 elements.
MAX_COLOURED_FILE_SIZE = 50_000
# The language of a code block by the extension of the file, as Pandoc knows
# it. Texts without a syntax, such as logs, are not here.
LANGUAGES = {
    "bash": "bash",
    "c": "c",
    "cpp": "cpp",
    "cs": "cs",
    "css": "css",
    "diff": "diff",
    "f90": "fortranfree",
    "go": "go",
    "h": "cpp",
    "hpp": "cpp",
    "hs": "haskell",
    "htm": "html",
    "html": "html",
    "ini": "ini",
    "java": "java",
    "jl": "julia",
    "js": "javascript",
    "json": "json",
    "jsx": "javascriptreact",
    "kt": "kotlin",
    "lua": "lua",
    "m": "matlab",
    "mjs": "javascript",
    "patch": "diff",
    "php": "php",
    "pl": "perl",
    "ps1": "powershell",
    "py": "python",
    "r": "r",
    "rb": "ruby",
    "rs": "rust",
    "scala": "scala",
    "scss": "scss",
    "sh": "bash",
    "sql": "sql",
    "svg": "xml",
    "swift": "swift",
    "tex": "latex",
    "toml": "toml",
    "ts": "typescript",
    "xml": "xml",
    "yaml": "yaml",
    "yml": "yaml",
}

# JSON on one line that is at most this long is shown as it is, and an array
# without other arrays or objects is kept on one line.
_SHORT_JSON = 80
_JSON_TOKEN_RE = re.compile(r'"(?:[^"\\]|\\.)*"|[][{}:,]|[^][{}:,"\s]+')
_FENCE_RE = re.compile(r"`{3,}")
_TICKS_RE = re.compile(r"`+")
# Attributes that make a block something else than the text in it.
_OTHER_BLOCK_ATTRS = ("plugin", "rd", "rp", "settings", "area", "area_end")


def _code_parts(md: str) -> tuple[str, str] | None:
    """Split a code block to its first line and its content.

    :param md: Markdown of the block.
    :return: The first line and the content, or None if the block is not
        one whole code block.
    """
    lines = md.split("\n")
    fence = _FENCE_RE.match(lines[0])
    if fence is None or len(lines) < 3 or lines[-1] != fence.group():
        return None
    return lines[0], "\n".join(lines[1:-1])


def _fenced(first_line: str, text: str) -> str:
    """Make a code block whose fence is longer than any backticks in it.

    :param first_line: First line of the block, with at least three backticks.
    :param text: The content.
    :return: Markdown of the block.
    """
    fence = _FENCE_RE.match(first_line)
    assert fence is not None
    longest = max((len(t) for t in _TICKS_RE.findall(text)), default=0)
    ticks = "`" * max(len(fence.group()), longest + 1)
    return f"{ticks}{first_line[fence.end():]}\n{text}\n{ticks}"


def _indented_json(text: str) -> str:
    """Put valid JSON on many lines. Only the white space changes.

    The values are not parsed and written again, because that could change
    them: a long number would be rounded and a repeated key lost.

    :param text: The JSON.
    :return: The same tokens with line ends and indentation.
    """
    tokens = _JSON_TOKEN_RE.findall(text)
    out: list[str] = []
    depth = i = 0
    while i < len(tokens):
        token = tokens[i]
        if token in "[{":
            end = i + 1
            while tokens[end] not in ("[", "{", "]", "}"):
                end += 1
            values = [t for t in tokens[i + 1 : end] if t != ","]
            line = token + ", ".join(values) + tokens[end]
            is_flat = tokens[end] in "]}"
            if is_flat and (not values or token == "[" and len(line) <= _SHORT_JSON):
                out.append(line)
                i = end + 1
                continue
            depth += 1
            out.append(token + "\n" + "  " * depth)
        elif token in "]}":
            depth -= 1
            out.append("\n" + "  " * depth + token)
        elif token == ",":
            out.append(",\n" + "  " * depth)
        else:
            out.append(": " if token == ":" else token)
        i += 1
    return "".join(out)


def shown_markdown(md: str) -> str:
    """Return a code block of a plainfile document as a page shows it.

    Programs often write JSON on one long line, so it is shown indented.
    The document, the file in a ZIP and /print stay as they are. JSON that
    already has many lines has the layout that its author chose.

    :param md: Markdown of the block.
    :return: The Markdown to show; the same if it is not JSON on one long
        line, for example because of a conflict, or if it is too large.
    """
    parts = _code_parts(md)
    if parts is None or not re.match(r"`+\s*json\b", parts[0]):
        return md
    text = parts[1].strip()
    if "\n" in text or not _SHORT_JSON < len(text) <= MAX_COLOURED_FILE_SIZE:
        return md
    try:
        json.loads(text)
    except (ValueError, RecursionError):
        return md
    return _fenced(parts[0], _indented_json(text))


def _plain_setting(blocks: list[dict[str, Any]]) -> Any:
    """Return the value of the plainfile setting of a pure text document.

    :param blocks: All blocks of the document.
    :return: The value, or None if the document is not a settings block with
        the setting and one ordinary code block.
    """
    if len(blocks) != 2:
        return None
    settings, code = blocks
    code_attrs = code.get("attrs") or {}
    if (
        "settings" not in (settings.get("attrs") or {})
        or any(attr in code_attrs for attr in _OTHER_BLOCK_ATTRS)
        or _code_parts(str(code.get("md") or "")) is None
    ):
        return None
    try:
        values = YamlBlock.from_markdown(str(settings.get("md") or "")).values
    except Exception:  # Invalid YAML is a text to fix, not a setting.
        return None
    return values.get(PLAIN_FILE_KEY) or None


def plain_content(blocks: list[dict[str, Any]]) -> bytes | None:
    """Return the file that a pure text document is in a ZIP.

    :param blocks: All blocks of the document.
    :return: Content of the file, or None for an ordinary document.
    """
    setting = _plain_setting(blocks)
    if setting is None:
        return None
    parts = _code_parts(str(blocks[1]["md"]))
    assert parts is not None
    text = parts[1]
    if setting == CRLF_VALUE:
        text = text.replace("\n", "\r\n")
    return text.encode("utf-8")


def plain_template(blocks: list[dict[str, Any]]) -> str:
    """Return a pure text document without the content of the file.

    :param blocks: Blocks of a document that has plain_content.
    :return: Source of the document with an empty code block.
    """
    parts = _code_parts(str(blocks[1]["md"]))
    assert parts is not None
    code = {**blocks[1], "md": _fenced(parts[0], "")}
    writer = DocumentWriter([blocks[0], code])  # type: ignore[no-untyped-call]
    return str(writer.get_text())


def fill_plain_template(template: str, data: bytes) -> str | None:
    """Put the content of a file into the document that it belongs to.

    The line ends in TIM are always LF; the setting of the document tells
    which ones an export gives.

    :param template: Source from plain_template, possibly from another TIM.
    :param data: Content of the file.
    :return: Source of the document, or None if TIM cannot keep the content
        as it is, or if the template is not one of a pure text document.
    """
    try:
        text = data.decode("utf-8").replace("\r\n", "\n")
    except UnicodeDecodeError:
        return None
    blocks = DocumentParser(template).get_blocks()
    if _plain_setting(blocks) is None:
        return None
    parts = _code_parts(str(blocks[1]["md"]))
    assert parts is not None
    blocks[1]["md"] = _fenced(parts[0], text)
    writer = DocumentWriter(blocks)  # type: ignore[no-untyped-call]
    source = str(writer.get_text())
    # The parser splits lines also at rare characters such as form feeds.
    parsed = DocumentParser(source).get_blocks()
    if _plain_setting(parsed) is None:
        return None
    kept = _code_parts(str(parsed[1]["md"]))
    return source if kept is not None and kept[1] == text else None


def new_plain_source(name: str, data: bytes) -> str | None:
    """Make the document of a new pure text file.

    :param name: Name of the file. A .tex file gets the setting texplain, so
        that /print makes a PDF of it; for others textplain makes /print
        choose the format by the extension. The extension also gives the
        language that colours the text.
    :param data: Content of the file.
    :return: Source of the document without ids, or None if an export would
        not give exactly the same bytes, or if the file is too large.
    """
    if len(data) > MAX_PLAIN_FILE_SIZE:
        return None
    extension = PurePosixPath(name).suffix[1:].lower()
    mode = "texplain" if extension == "tex" else "textplain"
    coloured = len(data) <= MAX_COLOURED_FILE_SIZE
    language = LANGUAGES.get(extension, "") if coloured else ""
    value = CRLF_VALUE if b"\r\n" in data else "true"
    template = (
        f'``` {{settings=""}}\n{mode}: true\n{PLAIN_FILE_KEY}: {value}\n```\n\n'
        f'```{language} {{nomacros="true"}}\n\n```\n'
    )
    source = fill_plain_template(template, data)
    if source is None or plain_content(DocumentParser(source).get_blocks()) != data:
        return None
    return source
