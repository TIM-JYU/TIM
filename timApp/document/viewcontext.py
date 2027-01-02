import json
import re
from dataclasses import dataclass, replace
from enum import Enum
from typing import Any


class ViewRoute(Enum):
    Answers = "answers"
    Lecture = "lecture"
    ShowSlide = "show_slide"
    Slide = "slide"
    Teacher = "teacher"
    Velp = "velp"
    View = "view"
    Review = "review"
    Unknown = "unknown"
    PostAnswer = "post_answer"

    @property
    def teacher_or_see_answers(self) -> bool:
        return self in teacher_or_see_answers

    @property
    def is_review(self) -> bool:
        return self == ViewRoute.Review


teacher_or_see_answers = {ViewRoute.Teacher, ViewRoute.Answers, ViewRoute.PostAnswer}

viewmode_routes = {
    ViewRoute.Lecture,
    ViewRoute.ShowSlide,
    ViewRoute.Slide,
    ViewRoute.Velp,
    ViewRoute.View,
    ViewRoute.Review,
}

ITEM_ROUTE_NAMES = frozenset(
    {route.value for route in ViewRoute if route != ViewRoute.Unknown} | {"manage"}
)
"""Routes that start an address of a document or folder, such as /view/a/b.
They are not allowed as names of items at the top level, so that an address
can be told from a path without its leading slash."""

DEFAULT_VIEWMODE_TEMPLATE = "view_html"

viewmode_templates = {
    ViewRoute.ShowSlide: "show_slide",
    ViewRoute.Slide: "slide",
}


@dataclass(frozen=True)
class OriginInfo:
    doc_id: int
    par_id: str


# Mypy needs capital "Tuple" here.
UrlMacros = tuple[tuple[str, str], ...]
ExtraMacros = dict[str, object]


@dataclass(frozen=True)
class ViewContext:
    route: ViewRoute
    preview: bool
    partial: bool = False
    hide_names_requested: bool = False
    urlmacros: UrlMacros = ()
    extramacros: str = ""
    origin: OriginInfo | None = None
    for_cache: bool = False

    @property
    def viewmode(self) -> bool:
        return self.route in viewmode_routes

    @property
    def url_params(self) -> UrlMacros:
        return self.urlmacros  # TODO urlmacros should be a subset of all params

    @property
    def extra_macros(self) -> ExtraMacros:
        if not self.extramacros:
            return {}
        em = json.loads(self.extramacros)
        return em  # TODO same tape for url and extra macros

    @property
    def url_macros_dict(self) -> dict[str, str]:
        return dict(self.urlmacros)

    def get_url_param(self, key: str) -> str | None:
        for k, v in self.url_params:
            if k == key:
                return v
        return None

    @property
    def args(self) -> dict[str, str]:
        return {k: v for k, v in self.url_params}

    def isview(self, ret_val: bool, mode: Any = None) -> bool:
        if not isinstance(mode, str):
            if self.preview or self.route == ViewRoute.Unknown:
                return True
            if self.viewmode:
                return ret_val
            return not ret_val
        if re.match(mode, self.route.value):
            return ret_val
        return not ret_val

    def copy(self, **changes: Any) -> "ViewContext":
        return replace(self, **changes)

    def viewroute(self) -> str:
        return self.route.value


default_view_ctx = ViewContext(ViewRoute.View, False)


def copy_of_default_view_ctx(extramacros: ExtraMacros) -> ViewContext:
    return ViewContext(ViewRoute.View, False, extramacros=json.dumps(extramacros))


def viewroute_from_str(s: str) -> ViewRoute | None:
    try:
        return ViewRoute(s)
    except ValueError:
        return None
