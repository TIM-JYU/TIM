import re
from copy import deepcopy
from enum import Enum
from textwrap import shorten
from typing import Any, Generator, Iterator, TypeAlias

import yaml
from yaml import YAMLError, CSafeLoader, Event, AliasEvent, NodeEvent
from yaml.parser import ParserError
from yaml.scanner import ScannerError

from timApp.document.randutils import hashfunc
from timApp.document.settingsources import SettingSource, SettingSources
from timApp.util.utils import count_chars_from_beginning


class BlockEndMissingError(YAMLError):
    def __init__(self, end_str: str) -> None:
        super().__init__(f"Missing multiline terminator: {end_str}")
        self.end_str = end_str


class DuplicateKeyMergeHintError(YAMLError):
    def __init__(self, key: str):
        super().__init__(
            f'Using merge hints in a key ("{key}") having same name in different levels is not currently supported'
        )


class InvalidIndentError(YAMLError):
    def __init__(self, line: str):
        super().__init__(
            f'The line "{shorten(line, width=30, placeholder="...")}" '
            f"must be indented at least as much as the first line."
        )


class MergeStyle(Enum):
    Replace = "r"
    Append = "a"
    ReplaceIfNotExist = "r?"
    ReplaceOnlyIfExists = "r!"


# The longest first, so that r does not hide r? and r!.
MERGE_HINT_PATTERN = "|".join(
    re.escape(m.value) for m in sorted(MergeStyle, key=lambda m: -len(m.value))
)

YamlMergeInfo: TypeAlias = dict[str, MergeStyle]

yaml_loader = CSafeLoader


class YamlBlock:
    def __init__(
        self, values: dict | None = None, merge_hints: YamlMergeInfo | None = None
    ):
        self.values = values if values is not None else {}
        self.merge_hints = merge_hints
        self.settings_hash = ""
        self._recursive_settings = None
        self.has_unresolved_macros = False
        # Which blocks the values come from; None unless they are asked for.
        self.sources: SettingSources | None = None

    def __eq__(self, o: object) -> bool:
        if isinstance(o, self.__class__):
            return self.__dict__ == o.__dict__
        elif isinstance(o, dict):
            return self.values == o
        return NotImplemented

    def __repr__(self):
        return f"{self.__class__.__name__}({self.__dict__})"

    def __setitem__(self, key: str, value):
        self.values.__setitem__(key, value)

    def __getitem__(self, item: str):
        return self.values.__getitem__(item)

    def get(self, key: str, default=None):
        return self.values.get(key, default)

    def pop(self, key: str, default=None):
        return self.values.pop(key, default)

    @staticmethod
    def from_markdown(md: str):
        source_hash = hashfunc(md)
        stripped = strip_code_block(md, preserve_lines=True)
        values, hints = parse_yaml(stripped)
        result = YamlBlock(values=values, merge_hints=hints)
        result.settings_hash = source_hash
        return result

    def merge_with(self, other: "YamlBlock", combine: bool = False) -> "YamlBlock":
        """
        Merges another block over this one.

        :param other: The block to merge. Its merge hints are used.
        :param combine: Whether the result is still to be merged over other
            blocks. Merging it gives then the same values as merging this and
            the other block one after the other.
        :return: The merged block. This block is not changed.
        """
        new_vals = deepcopy(self.values)
        sources = None
        if self.sources is not None or other.sources is not None:
            sources = self.sources.copy() if self.sources else SettingSources()
        _merge_values(
            new_vals,
            other.values,
            other.merge_hints or {},
            combine,
            sources,
            other.sources,
        )
        hints = _combine_hints(self, other) if combine else other.merge_hints
        result = YamlBlock(values=new_vals, merge_hints=hints)
        result.sources = sources
        result.settings_hash = hashfunc(f"{self.settings_hash}:{other.settings_hash}")
        result.has_unresolved_macros = (
            self.has_unresolved_macros or other.has_unresolved_macros
        )
        return result

    def set_source(self, source: SettingSource) -> None:
        """
        Tells which block all the values of this block come from.

        Recursive settings remember it until their values are known.

        :param source: The source of the values.
        """
        self.sources = SettingSources.of_value(self.values, source)
        if self._recursive_settings:
            self._recursive_settings["source"] = source

    def to_markdown(self):
        return yaml.dump(self.values, default_flow_style=False)

    def set_recursive_settings(self, value):
        self._recursive_settings = value

    def pop_recursive_settings(self):
        rec = self._recursive_settings
        self._recursive_settings = None
        return rec


missing_space_after_colon = re.compile(
    "^[ \t]*[^ :[\\]()'\"]*:[^ /=:]"
)  # kissa:istuu mutta ei http://koti tai a:=5
# The comment of a normal multiline string, with its merge hint
_multiline_comment = rf" +#(?:(?:{MERGE_HINT_PATTERN})(?: .*)?| .*)"
multiline_unindented_string = re.compile(
    r"""^( *)([^ :"']+): *([|>][+-]?)([0-9]*)"""
    rf"""(?!{_multiline_comment}$) *([^ 0-9+-]+[^ ]*)"""
    rf"""(?: +#?({MERGE_HINT_PATTERN})(?: .*)?| +#.*)? *$"""
)  # program: ||| or  program: |!!! or  program: |0!!! #a
normal_multiline_indented_string = re.compile(
    rf"""^( *)([^ :"']+): *([|>][+-]?)([0-9]*)(?:{_multiline_comment})? *$"""
)  # program: | or  program: |+2 or  program: | #a
multiline_unindented_obj_string = re.compile(
    """^( *)([^ :"']+): *@ *([^ 0-9+-]+[^ ]*)$"""
)  # object: @|| or  object: @!!!


merge_hint_comment = re.compile(rf"(?:^|\s)#({MERGE_HINT_PATTERN})(?:\s|$)")  # a: 1 #r
quoted_string = re.compile(r""""(?:[^"\\]|\\.)*"|'[^']*'""")


def strip_code_block(md: str, preserve_lines: bool = False) -> str:
    """Strips surrounding code block fences (e.g. ```) from a Markdown block.

    :param md: The Markdown text potentially wrapped in code block markers.
    :param preserve_lines: If True, replaces stripped leading blank lines and the opening
        fence with newlines so that line numbers match the original Markdown block.
        The newline before the closing fence is kept too, so that a multiline
        string is the same as the last attribute as elsewhere.
    :return: The inner content of the code block, or the original string if no code block is found.
    """
    code_block_marker = get_code_block_str(md)
    if len(code_block_marker) < 3:
        return md
    if not preserve_lines:
        # Strip only after verifying we have a code block, otherwise we might break YAML spacing
        md = md.strip()
        return md.split("\n", 1)[1].rstrip(f"\n{code_block_marker}")

    # Preserve exact line numbers by replacing stripped leading lines and opening fence with newlines
    lines = md.splitlines()
    start_idx = 0
    while start_idx < len(lines) and not lines[start_idx].strip():
        start_idx += 1
    end_idx = len(lines) - 1
    while end_idx > start_idx and not lines[end_idx].strip():
        end_idx -= 1
    if end_idx > start_idx and lines[end_idx].strip() == code_block_marker:
        end_idx -= 1
        last_newline = "\n"
    else:
        last_newline = ""
    leading_newlines = "\n" * (start_idx + 1)
    return (
        leading_newlines + "\n".join(lines[start_idx + 1 : end_idx + 1]) + last_newline
    )


def get_code_block_str(md: str) -> str:
    md = md.lstrip()  # Strip to ensure correct count
    code_block_marker = "`" * count_chars_from_beginning(md, "`")
    return code_block_marker


def compare_same(s1: str, s2: str, n: int) -> bool:
    """
    :param s1: string than can contain max n spaces at the beginning
    :param s2: string to oompare, no spaces in the beginning
    :param n: how many spaces allowed to caintain still to be same
    :return: True is same False other
    """
    if not n:
        n = 0
    i = s1.find(s2)
    if i < 0 or i > n:  # No match or too far
        return False
    if i + len(s2) != len(s1):  # The end part is not exactly same
        return False
    return count_chars_from_beginning(s1, " ") <= n


def correct_obj(text: str) -> str:
    """
    Also gives another way to write unindented object attributes, by starting
    the attribute like: `object: @!!`  (`!!` could any combinations of chars except space)
    and ending it by `!!` in first column.

    :param text: Text to convert to proper YAML.
    :return: Text that is proper YAML obj
    """
    """
     Problem analyze:
        il = attribute line indent len,   fi = first line indent
        indent = string that must be inserted to every line, len = it's length

        |a1: @!            il = 0, fi = 0     il-fi+1  = 1 
        |a            => indent=" "   len 1 

        |a1: @!            il = 0, fi = 4     il-fi+1  = -3 
        |    a        => indent=""    len 0

        |a1: @!            il = 0, fi = 1     il-fi+1  = 2
        | a           => indent=""    len 0

        | a1: @!           il = 1  fi = 1     il-fi+1  = 2
        | a           => indent=" "   len 1

        |  a1: @!          il = 2  fi = 0     il-fi+1  = 2
        |a            => indent="   " len 3

        |  a1: @!          il = 2  fi = 1     il-fi+1  = 2  
        | a           => indent="  "  len 2

    Note: This is almost the same as correct_yaml-body but no hint handling.
    It may be possible to put them just one code but then it is even more difficult to
    understand what is happening.  One small difference is that in this code we look for @
    and do not put it back as we do with | in correct_yaml.

    And the idea is to run this as many times as there is no changes any more in object level.
    The objects could be nested, string can not be.  There is still a problem that if string
    includes object start, this function will destroy it, f.ex:

        |a1: |!!
        |cat
        |  o1: @!
        |a:1
        |!
        |!!

    even should be    

        |a1: |
        | cat
        |   o1: @!
        | a:1

    There are testcases for all these things in timApp/tests/unit/test_correct_yaml.py

    """
    # don't use splitlines here - it loses the possible last trailing newline character, and we don't want that.
    while True:  # repeat until n == 0
        lines = text.split("\n")
        n = 0  # count how many unindented object block found and how many handled
        s = ""
        multiline = False
        multiline_string = False
        end_str = ""
        indent: str = ""
        multiline_first_indent = None
        original_indent_len = 0
        max_allowed_spaces = 0
        lf = ""
        for line in lines:
            line = line.rstrip()
            r2 = multiline_unindented_string.match(line)
            if (
                r2 and not multiline
            ):  # we have multiline string, and we do nothing until it ends
                end_str = r2.group(5)
                indent = r2.group(1)
                max_allowed_spaces = original_indent_len = len(indent)
                indent = ""  # no changes while in multilinestring
                multiline_string = multiline = True
                multiline_first_indent = None
                s = s + lf + line
                lf = "\n"
                continue
            else:
                r = multiline_unindented_obj_string.match(line)
                if r and not multiline_string:
                    n += 1
                if r and not multiline:
                    end_str = r.group(3)
                    indent = r.group(1)
                    max_allowed_spaces = original_indent_len = len(indent)
                    multiline = True
                    multiline_first_indent = None
                    line, _ = line.split("@", 1)
                    s = s + lf + line.rstrip()
                    lf = "\n"
                    continue
            if multiline:
                if compare_same(line, end_str, max_allowed_spaces):
                    multiline = False
                    if multiline_string:
                        s = s + lf + line
                        multiline_string = False
                    else:  # one more unindented object handled
                        n -= 1
                    continue
                if multiline_first_indent is None:
                    multiline_first_indent = count_chars_from_beginning(line, " ")
                    needed_indent_length = max(
                        original_indent_len - multiline_first_indent + 1, 0
                    )
                    if (
                        not multiline_string
                    ):  # we do not touch multiline strings in this function
                        indent = " " * needed_indent_length
                    max_allowed_spaces = original_indent_len + multiline_first_indent
                else:
                    if line and multiline_first_indent > count_chars_from_beginning(
                        line, " "
                    ):
                        raise InvalidIndentError(line)
                line = indent + line
            s = s + lf + line
            lf = "\n"
        if multiline:
            raise BlockEndMissingError(end_str)
        if n == 0:
            return s
        text = s
    # until n = 0


def correct_yaml(text: str) -> tuple[str, YamlMergeInfo, list[int]]:
    """Inserts missing spaces after `:` Like `width:20` => `width: 20`
    Also gives another way to write multiline attributes, by starting
    the multiline like: `program: |!!` (`!!` could any combinations of chars except space)
    and ending it by `!!` in first column. With `|0!!` also the first line can
    have spaces that belong to the text.

    A merge hint can be given after any key, as in `a: [1] #a`. See MergeStyle.

    :param text: Text to convert to proper YAML.
    :return: Tuple of (proper YAML text, merge hints, 1-based original line numbers).
    """
    if text.find(":@") >= 0:
        text = correct_obj(text)
    lines = text.split("\n")
    out_lines: list[str] = []
    line_map: list[int] = []
    multiline = False
    end_str = ""
    indent: str = ""
    merge_hints = {}
    encountered_keys = set()
    multiline_first_indent = None
    original_indent_len = 0
    max_allowed_spaces = 0
    end_match = None

    def add_hint(hint_key: str, hint_text: str | None) -> None:
        """
        Saves the merge hint of a key.

        :param hint_key: The key.
        :param hint_text: The hint, or None if there is none.
        :raises DuplicateKeyMergeHintError: If the key is already used.
        """
        if hint_text is None:
            return
        if hint_key in encountered_keys:
            raise DuplicateKeyMergeHintError(hint_key)
        merge_hints[hint_key] = MergeStyle(hint_text)

    for orig_line_num, line in enumerate(lines, start=1):
        line = line.rstrip()
        if end_match:  # to protect : space insertion while in normal | or >
            if not end_match.match(line):
                out_lines.append(line)
                line_map.append(orig_line_num)
                continue
            end_match = None
        if missing_space_after_colon.match(line) and not multiline:
            line = line.replace(":", ": ", 1)
        r = normal_multiline_indented_string.match(line)
        if r and not multiline:
            indent = r.group(1)
            spacereg = ""
            spaces = len(indent)
            if spaces != 0:
                spacereg = " {0," + str(spaces) + "}"
            em = "^" + spacereg + "[^ ]+.*$"
            end_match = re.compile(em)
            m = merge_hint_comment.search(line)
            add_hint(r.group(2), m.group(1) if m else None)
            out_lines.append(line)
            line_map.append(orig_line_num)
            continue
        r = multiline_unindented_string.match(line)
        if r and not multiline:
            end_str = r.group(5)
            indent = r.group(1)
            multiline_first_indent = None
            fls = 0
            indicator = r.group(4)
            if indicator:
                fls = int(indicator)
                if fls == 0:
                    # Not allowed in YAML. One space is added to every line.
                    indicator = "1"
                multiline_first_indent = 0
                needed_indent_length = max(len(indent) - fls + 1, 0)
                indent = " " * needed_indent_length
            original_indent_len = len(indent)
            max_allowed_spaces = original_indent_len + fls
            multiline = True
            key = r.group(2)
            add_hint(key, r.group(6))
            out_lines.append(line[: r.start(3)] + r.group(3) + indicator)
            line_map.append(orig_line_num)
            encountered_keys.add(key)
            continue
        if multiline:
            if compare_same(line, end_str, max_allowed_spaces):
                multiline = False
                continue
            if multiline_first_indent is None:
                multiline_first_indent = count_chars_from_beginning(line, " ")
                needed_indent_length = max(
                    original_indent_len - multiline_first_indent + 1, 0
                )
                indent = " " * needed_indent_length
                max_allowed_spaces = original_indent_len + multiline_first_indent
            else:
                if line and multiline_first_indent > count_chars_from_beginning(
                    line, " "
                ):
                    raise InvalidIndentError(line)
            line = indent + line
        else:
            key, _, rest = line.partition(":")
            key = key.strip()
            if key and not key.startswith("#"):
                if key in encountered_keys and key in merge_hints:
                    raise DuplicateKeyMergeHintError(key)
                # A hint inside quotes is a part of the value.
                m = merge_hint_comment.search(quoted_string.sub("''", rest))
                add_hint(key, m.group(1) if m else None)
                encountered_keys.add(key)
        out_lines.append(line)
        line_map.append(orig_line_num)

    if multiline:
        raise BlockEndMissingError(end_str)
    return "\n".join(out_lines), merge_hints, line_map


def verify_anchor_depth(text: str, max_depth=3) -> None:
    """
    Verifies that the given YAML file does not include too deep anchor references.

    Anchor references can be used for quadratic growth DoS attacks when YAML is being iterated through.
    The method verifies that the maximum reference depth is within the provided value. Default max depth is 3.

    If YAML includes deep references, YAMLError is thrown.

    :param text: YAML to check
    :param max_depth: Maximum anchor reference depth
    """
    parser: Generator[Event] = yaml.parse(text, yaml_loader)
    context_depths = {}
    current_context = None
    for p in parser:
        if isinstance(p, AliasEvent) and current_context:
            depths = context_depths[current_context]
            if p.anchor not in depths:
                depth = max([*context_depths[p.anchor].values(), 0]) + 1
                if depth > max_depth:
                    raise YAMLError("Markup includes too deep anchor references")
                depths[p.anchor] = depth
            continue
        if isinstance(p, NodeEvent) and p.anchor is not None:
            context_depths[p.anchor] = {}
            current_context = p.anchor


def parse_yaml(text: str) -> tuple[dict, YamlMergeInfo]:
    """Parses the specified text as (customized) YAML.

    :param text: The text to parse.
    :return: The parsed YAML as a dict.
    """

    orig_rows = text.split("\n")
    text, hints, line_map = correct_yaml(text)

    try:
        verify_anchor_depth(text)
        values = yaml.load(text, yaml_loader)
    except ValueError as e:
        raise YAMLError(str(e)) from e
    except (ScannerError, ParserError) as e:
        cm = e.context_mark
        pm = e.problem_mark

        context_line: int = (
            cm.line if cm is not None and isinstance(cm.line, int) else -1
        )
        problem_line: int = (
            pm.line if pm is not None and isinstance(pm.line, int) else -1
        )
        problem_col: int = (
            pm.column if pm is not None and isinstance(pm.column, int) else -1
        )

        orig_ctx_line = (
            line_map[context_line] if 0 <= context_line < len(line_map) else -1
        )
        orig_prob_line = (
            line_map[problem_line] if 0 <= problem_line < len(line_map) else -1
        )

        loc = ""
        if orig_prob_line > 0 and problem_col >= 0:
            loc = f" (line {orig_prob_line}, column {problem_col + 1})"
        elif orig_prob_line > 0:
            loc = f" (line {orig_prob_line})"

        problem = e.problem or str(e)
        msg = f"{problem}{loc}"

        if 0 < orig_ctx_line <= len(orig_rows) and orig_ctx_line != orig_prob_line:
            msg += f"<br>\n{orig_ctx_line}: {orig_rows[orig_ctx_line - 1]}"

        if 0 < orig_prob_line <= len(orig_rows):
            problem_text = orig_rows[orig_prob_line - 1]
            msg += f"<br>\n{orig_prob_line}: {problem_text}"
            if (
                0 <= problem_col < len(problem_text)
                and problem_text[problem_col] == "%"
            ):
                msg += (
                    "<br>\nHint: Values starting with '%' (like %%macro%%) "
                    "must be enclosed in quotes, e.g. key: '%%macro%%'."
                )
        raise YAMLError(msg) from e

    if isinstance(values, str):
        raise YAMLError("Markup must not be a mere string.")
    # empty YAML is equal to null, so we avoid that by returning {} in that case
    return (values or {}), hints


def merge(
    a: dict,
    b: dict,
    merge_info: YamlMergeInfo | None = None,
    a_sources: SettingSources | None = None,
    b_sources: SettingSources | None = None,
):
    """Merges two dictionaries recursively. Stores the result in the first dictionary.

    :param merge_info: The merge hints to use while merging.
    :param a: The first dictionary.
    :param b: The second dictionary.
    :param a_sources: The sources of the first dictionary, if they are to be merged too.
    :param b_sources: The sources of the second dictionary.

    """
    _merge_values(a, b, merge_info or {}, False, a_sources, b_sources)


default_append_keys = {"css", "themes", "ADDFOREVERY", "CADDFOREVERY"}


def _merge_values(
    a: dict[str, Any],
    b: dict[str, Any],
    hints: YamlMergeInfo,
    combine: bool,
    a_sources: SettingSources | None = None,
    b_sources: SettingSources | None = None,
) -> None:
    """
    Merges a dictionary into another one recursively, and their sources if given.

    :param a: The dictionary that is changed.
    :param b: The dictionary that is merged.
    :param hints: The merge hints of b.
    :param combine: Whether the result is still to be merged over others. The
        keys that only replace others are then kept.
    :param a_sources: The sources of a.
    :param b_sources: The sources of b.
    """
    only_existing = not combine and MergeStyle.ReplaceOnlyIfExists in hints.values()
    for key, value in b.items():
        hint = hints.get(key)
        a_src = a_sources.child(key) if a_sources is not None else None
        b_src = b_sources.children.get(key) if b_sources is not None else None
        # What happens to the earlier value
        style = MergeStyle.Replace
        if key not in a:
            if only_existing and hint == MergeStyle.ReplaceOnlyIfExists:
                style = MergeStyle.ReplaceIfNotExist
            elif only_existing and isinstance(value, dict):
                # The inner keys may have the hint.
                a[key] = {}
                _merge_values(a[key], value, hints, combine, a_src, b_src)
                if a_src is not None and b_src is not None:
                    a_src.definitions += b_src.definitions
                continue
            else:
                a[key] = value
        elif hint == MergeStyle.ReplaceIfNotExist:
            style = MergeStyle.ReplaceIfNotExist
        elif hint in (MergeStyle.Replace, MergeStyle.ReplaceOnlyIfExists):
            a[key] = value
        elif isinstance(a[key], dict) and isinstance(value, dict):
            _merge_values(a[key], value, hints, combine, a_src, b_src)
            if a_src is not None and b_src is not None:
                a_src.definitions += b_src.definitions
            continue
        elif (
            a[key] != value
            and type(a[key]) is type(value)
            and isinstance(value, (str, list, set))
            and (hint == MergeStyle.Append or key in default_append_keys)
        ):
            style = MergeStyle.Append
            if isinstance(value, set):
                a[key] = a[key] | value
            else:
                a[key] = a[key] + value
        else:
            # Also if the values are equal: changing the earlier one has no
            # effect any more.
            a[key] = value
        if a_src is not None and b_src is not None:
            if style == MergeStyle.Replace:
                a_src.replace_with(b_src)
            elif style == MergeStyle.Append:
                a_src.add(b_src)
            else:
                a_src.add_overridden(b_src)


def _all_items(values: dict[str, Any]) -> Iterator[tuple[str, Any]]:
    """
    Gets the keys of a dictionary and of the dictionaries in it.

    :param values: The dictionary.
    :return: The keys and their values.
    """
    for key, value in values.items():
        yield key, value
        if isinstance(value, dict):
            yield from _all_items(value)


def _combine_hints(first: YamlBlock, second: YamlBlock) -> YamlMergeInfo:
    """
    Gets the merge hints for two blocks that are merged into one.

    :param first: The first block.
    :param second: The block that is merged over the first one.
    :return: The hints for merging the result over other blocks.
    """
    result = dict(first.merge_hints or {})
    hints = second.merge_hints or {}
    first_keys = {key for key, _ in _all_items(first.values)}
    for key, value in _all_items(second.values):
        hint = hints.get(key)
        if key not in first_keys:
            if hint:
                result[key] = hint
        elif hint in (MergeStyle.Append, MergeStyle.ReplaceIfNotExist):
            # The first block decides what happens to the earlier values.
            pass
        elif hint is None:
            if not isinstance(value, dict) and key not in default_append_keys:
                result.pop(key, None)
        elif (
            hint == MergeStyle.Replace
            or result.get(key) != MergeStyle.ReplaceOnlyIfExists
        ):
            result[key] = MergeStyle.Replace
    return result
