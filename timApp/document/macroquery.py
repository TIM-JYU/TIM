"""Explains the macros in a text that is selected in the editor."""
from __future__ import annotations

import html
import re
from dataclasses import dataclass, field

from jinja2 import TemplateSyntaxError, nodes
from jinja2.meta import find_undeclared_variables

from timApp.auth.sessioninfo import user_context_with_logged_in
from timApp.document.docinfo import DocInfo
from timApp.document.docsettings import DocSettings
from timApp.document.documentparser import DocumentParser
from timApp.document.macroinfo import MacroInfo
from timApp.document.macrosource import (
    MacroSource,
    code_definition,
    find_macro_sources,
    get_setting_sources,
    is_builtin_macro,
)
from timApp.document.settingsources import SettingSources
from timApp.document.viewcontext import ViewContext, ViewRoute
from timApp.document.yamlblock import YamlBlock
from timApp.markdown.markdownconverter import expand_macros
from timApp.user.user import User

MAX_MACROS = 50
"""How many macros of the selection are explained at most."""
MAX_VALUE_LENGTH = 20000
"""How many characters of a value are returned at most."""

# Characters that do not appear in documents. They separate the value from the
# text that ADDFOREVERY adds, and mark the place of the cursor.
_START, _END, _CURSOR = "\x02", "\x03", "\x04"

_BLOCK_DEFINITIONS = re.compile(
    r"{%[-+]?\s*macro\s.*?{%[-+]?\s*endmacro\s*[-+]?%}"
    r"|{%[-+]?\s*set\s+[\w\s,.]+=.*?%}"
    r"|{%[-+]?\s*set\s+[^=%]*%}.*?{%[-+]?\s*endset\s*[-+]?%}",
    re.DOTALL,
)
_LOCAL_MACROS = re.compile(r"{!!!LOCAL(.*?)!!!}", re.DOTALL)


@dataclass
class MacroUse:
    """A macro that the selected text uses."""

    name: str
    status: str
    """value, function, undefined or error."""
    value: str | None = None
    """The value, or the message of the error."""
    local: bool = False
    """Whether the block itself defines the name."""
    builtin: bool = False
    """Whether TIM defines the name."""
    sources: list[MacroSource] = field(default_factory=list)


@dataclass
class MacroQueryResult:
    """The explanation of a selected text."""

    text: str
    """The text that was explained."""
    value: str | None = None
    """The value of the whole text, unless it is just one macro."""
    error: str | None = None
    macros: list[MacroUse] = field(default_factory=list)


class _Evaluator:
    """Calculates values of texts as in the block that is being edited."""

    def __init__(self, settings: DocSettings, macro_info: MacroInfo, block: str):
        """
        Collects the definitions of the block.

        :param settings: The settings of the document.
        :param macro_info: The macros of the document.
        :param block: The text of the block.
        """
        self.settings = settings
        self.macro_info = macro_info
        self.env = macro_info.jinja_env
        local = _LOCAL_MACROS.search(block)
        self.prelude = (local.group(0) if local else "") + "".join(
            m.group(0) for m in _BLOCK_DEFINITIONS.finditer(block)
        )

    def evaluate(self, text: str) -> tuple[str | None, str | None]:
        """
        Calculates the value of a text.

        A definition of the block may not work outside its place, for example
        in a loop. The value is then calculated without the definitions.

        :param text: The text that has macros.
        :return: The value and None, or None and the error message.
        """
        result = self._expand(self.prelude + _START + text + _END)
        if _START not in result and self.prelude:
            result = self._expand(_START + text + _END)
        _, start, rest = result.partition(_START)
        if not start:
            message = html.unescape(re.sub(r"<[^>]*>", "", result)).strip()
            return None, message
        return rest.partition(_END)[0][:MAX_VALUE_LENGTH], None

    def _expand(self, text: str) -> str:
        """
        Expands the macros of a text like those of a block.

        :param text: The text.
        :return: The expanded text, or the error as HTML.
        """
        return expand_macros(
            text, self.macro_info.get_macros(), self.settings, self.env
        )


def _macro_at_cursor(before: str, after: str, delimiter: str) -> str:
    """
    Finds the macro at the cursor.

    :param before: The text before the cursor.
    :param after: The text after the cursor.
    :param delimiter: The delimiter of macros.
    :return: The macro with its delimiters, or the word at the cursor if it is
        not between delimiters, as in a tag. Empty if there is neither.
    """
    line = before.rpartition("\n")[2] + after.partition("\n")[0]
    cursor = len(before.rpartition("\n")[2])
    pos = line.find(delimiter)
    while pos >= 0:
        end = line.find(delimiter, pos + len(delimiter))
        if end < 0:
            break
        end += len(delimiter)
        if pos <= cursor <= end:
            return line[pos:end]
        pos = line.find(delimiter, end)
    for m in re.finditer(r"\w+(?:\.\w+)*", line):
        if m.start() <= cursor <= m.end():
            return m.group(0)
    return ""


def _to_template(text: str, delimiter: str, char_macros: dict[str, str]) -> str:
    """
    Makes a template of the selected text.

    :param text: The selected text, which may lack one or both delimiters.
    :param delimiter: The delimiter of macros.
    :param char_macros: The char macros, which need no delimiters.
    :return: The template.
    """
    count = text.count(delimiter)
    if count % 2:
        return text + delimiter if text.startswith(delimiter) else delimiter + text
    if count or "{%" in text or any(c in text for c in char_macros):
        return text
    # One character of the delimiter may have been selected.
    return f"{delimiter}{text.strip(delimiter + ' ')}{delimiter}"


def _chain(node: nodes.Node) -> str | None:
    """
    Gets the dotted name of a value inside a macro.

    :param node: The expression.
    :return: The name, as a.b for a.b and a["b"], or None if the expression is
        something else.
    """
    if isinstance(node, nodes.Name):
        return node.name
    if isinstance(node, nodes.Getattr):
        base, attr = _chain(node.node), node.attr
    elif isinstance(node, nodes.Getitem) and isinstance(node.arg, nodes.Const):
        base, attr = _chain(node.node), node.arg.value
    else:
        return None
    if base is None or not isinstance(attr, str) or not attr.isidentifier():
        return None
    return f"{base}.{attr}"


def _used_names(node: nodes.Node, undeclared: set[str], found: list[str]) -> None:
    """
    Collects the names that a template uses, in their order.

    :param node: The template or a part of it.
    :param undeclared: The names that the template does not define itself.
    :param found: The list where the names are added.
    """
    name = _chain(node)
    if name is not None:
        if name.split(".")[0] in undeclared and name not in found:
            found.append(name)
        return
    for child in node.iter_child_nodes():
        _used_names(child, undeclared, found)


def _is_local(name: str, block: str) -> bool:
    """
    Tells whether the block that is being edited defines a name.

    :param name: The name.
    :param block: The text of the block.
    :return: True if the name is defined by a tag, including the variables of
        loops and the parameters of macros, or by the LOCAL macros.
    """
    n = re.escape(name)
    if code_definition(name).search(block) or re.search(
        rf"{{%[-+]?\s*(?:for\s+(?:[\w\s,()]*\W)?{n}(?:\W[\w\s,()]*)?\sin\s"
        rf"|macro\s+\w+\s*\((?:[^)]*\W)?{n}\W)",
        block,
    ):
        return True
    local = _LOCAL_MACROS.search(block)
    if not local:
        return False
    try:
        return name in YamlBlock.from_markdown(local.group(1)).values
    except Exception:
        # The value has the error of the LOCAL macros.
        return False


def _block_at(before: str, text: str) -> str:
    """
    Gets the block that has the place in the text of the editor.

    :param before: The text before the place.
    :param text: The text after the place.
    :return: The text of the block, or the whole text if the place is in the
        attributes of a block.
    """
    for b in DocumentParser(before + _CURSOR + text).get_blocks():
        if _CURSOR in b["md"]:
            return b["md"].replace(_CURSOR, "")
    return before + text


def explain_macros(
    d: DocInfo,
    before: str,
    selected: str,
    after: str,
    url_macros: dict[str, str],
    user: User,
) -> MacroQueryResult:
    """
    Tells the value of a selected text and where its macros are defined.

    :param d: The document that is being edited. Its saved settings are used.
    :param before: The text of the editor before the selection.
    :param selected: The selected text: a name, an expression or a text that
        has macros. If empty, the macro at the cursor is explained.
    :param after: The text of the editor after the selection.
    :param url_macros: The parameters of the URL of the document.
    :param user: The user who asks.
    :return: The explanation.
    """
    settings = d.document.get_settings()
    delimiter = settings.get_macro_delimiter()
    text = selected.strip() or _macro_at_cursor(before, after, delimiter)
    result = MacroQueryResult(text=text)
    if not text:
        return result

    macro_info = settings.get_macroinfo(
        ViewContext(ViewRoute.View, True, urlmacros=tuple(url_macros.items())),
        user_context_with_logged_in(None),
    )
    block = _block_at(before, selected + after)
    evaluator = _Evaluator(settings, macro_info, block)
    sources = get_setting_sources(d)
    char_macros = settings.get_yaml_block().get(DocSettings.charmacros_key)
    if not isinstance(char_macros, dict):
        char_macros = {}
    template = _to_template(text, delimiter, char_macros)

    parsed = template
    for k, v in char_macros.items():
        if k in template:
            result.macros.append(MacroUse(k, "value", str(v)))
            parsed = parsed.replace(k, str(v))
    # The global macros are replaced as text, always with %% as the delimiter.
    for k in settings.get_globalmacros():
        if f"%%{k}%%" in parsed:
            result.macros.append(MacroUse(str(k), "value"))
            parsed = parsed.replace(f"%%{k}%%", " ")
    text_macros = {m.name for m in result.macros}

    names: list[str] = []
    try:
        tree = evaluator.env.parse(parsed)
        # Jinja does not count its own functions, as range, as undeclared.
        undeclared = find_undeclared_variables(tree) | set(evaluator.env.globals)
        _used_names(tree, undeclared, names)
    except TemplateSyntaxError as e:
        result.error = e.message or "Syntax error"
        return result
    result.macros += [MacroUse(n, "undefined") for n in names if n not in text_macros]
    result.macros = result.macros[:MAX_MACROS]

    for m in result.macros:
        _explain_use(m, d, block, evaluator, sources, user, m.name in text_macros)

    only_name = len(result.macros) == 1 and template in (
        result.macros[0].name,
        f"{delimiter}{result.macros[0].name}{delimiter}",
    )
    if not only_name:
        result.value, result.error = evaluator.evaluate(template)
    return result


def _explain_use(
    m: MacroUse,
    d: DocInfo,
    block: str,
    evaluator: _Evaluator,
    sources: SettingSources,
    user: User,
    is_text: bool,
) -> None:
    """
    Fills in the value and the sources of a macro.

    :param m: The macro.
    :param d: The document that is being edited.
    :param block: The text of the block that has the macro.
    :param evaluator: Calculates the value.
    :param sources: The sources of the settings of the document.
    :param user: The user who asks.
    :param is_text: Whether the macro is a char macro or a global macro, which
        are replaced as text.
    """
    m.sources = find_macro_sources(d, m.name, user, sources)
    if is_text:
        if m.value is None:
            m.value, error = evaluator.evaluate(f"%%{m.name}%%")
            if error is not None:
                m.status, m.value = "error", error
        return
    first_name = m.name.split(".")[0]
    m.local = _is_local(first_name, block)
    m.builtin = is_builtin_macro(first_name) or (
        first_name in evaluator.env.globals and not m.sources and not m.local
    )
    delimiter = evaluator.env.variable_start_string
    value, error = evaluator.evaluate(
        f"{{% if {m.name} is undefined %}}U{{% elif {m.name} is callable %}}F"
        f"{{% else %}}V{delimiter}{m.name}{delimiter}{{% endif %}}"
    )
    if value is None:
        # A value inside an undefined macro is an error in Jinja.
        if error and "is undefined" in error:
            return
        m.status, m.value = "error", error
    elif value.startswith("F"):
        m.status = "function"
    elif value.startswith("V"):
        m.status, m.value = "value", value[1:]
