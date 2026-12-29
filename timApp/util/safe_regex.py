"""Compiling of regular expressions that users write.

Python cannot stop a search that takes too long. The time of a search can double
with each character of the text when a repeat has another repeat or
alternatives in it, as in (a+)+ or (a|ab)*, so such expressions are refused.
"""

import re
from re import _constants, _parser  # type: ignore[attr-defined]
from typing import Any

_REPEATS = (_constants.MAX_REPEAT, _constants.MIN_REPEAT)
SMALL_REPEAT = 10
"""A repeat of fewer times than this may have small varying repeats in it."""


def _varies(node: Any, only_unlimited: bool) -> bool:
    """Tell whether a part of an expression can match a text in many ways.

    :param node: The part, as Python parses it.
    :param only_unlimited: Whether only the repeats without an upper limit count.
    :return: True if it has a repeat of a varying number or alternatives.
    """
    if isinstance(node, tuple) and len(node) == 2:
        if node[0] in _REPEATS:
            low, high, _ = node[1]
            if high is _constants.MAXREPEAT or (not only_unlimited and low != high):
                return True
        if node[0] is _constants.BRANCH and not only_unlimited:
            return True
    if isinstance(node, (tuple, list, _parser.SubPattern)):
        return any(_varies(part, only_unlimited) for part in node)
    return False


def _is_slow(node: Any) -> bool:
    """Tell whether a part of an expression has a repeat in a repeat.

    :param node: The part, as Python parses it.
    :return: True if a search with it may take very long.
    """
    if isinstance(node, tuple) and len(node) == 2 and node[0] in _REPEATS:
        _, high, repeated = node[1]
        many = high is _constants.MAXREPEAT or high >= SMALL_REPEAT
        if high is _constants.MAXREPEAT or high > 1:
            if _varies(repeated, only_unlimited=not many):
                return True
    if isinstance(node, (tuple, list, _parser.SubPattern)):
        return any(_is_slow(part) for part in node)
    return False


def compile_user_regex(pattern: str) -> re.Pattern[str]:
    """Compile a regular expression that a user wrote.

    :param pattern: The expression.
    :return: The compiled expression.
    :raises re.error: If it is not valid, or a search with it may take very long.
    """
    try:
        compiled = re.compile(pattern)
        slow = _is_slow(_parser.parse(pattern))
    except (RecursionError, OverflowError) as e:
        raise re.error("the expression is too complex") from e
    if slow:
        raise re.error(
            "a repeat that has another repeat or alternatives in it is not allowed"
        )
    return compiled
