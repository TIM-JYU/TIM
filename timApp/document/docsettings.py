import functools

from dataclasses import dataclass, fields
from datetime import timedelta, datetime, timezone
from typing import (
    Optional,
    Iterable,
    TypeVar,
    Any,
    TYPE_CHECKING,
    Union,
    get_type_hints,
)

# noinspection PyPackageRequirements
import yaml
from marshmallow import ValidationError, EXCLUDE
from marshmallow.fields import Field

from timApp.markdown.markdownconverter import has_unresolved_macros
from timApp.markdown.autocounters import TimRecursiveSettingsEnvironment
from timApp.markdown.markdownconverter import expand_macros
from timApp.answer.pointsumrule import PointSumRule
from timApp.document.docparagraph import DocParagraph
from timApp.document.macroinfo import MacroInfo
from timApp.document.randutils import hashfunc
from timApp.document.settingsources import BlockRef, SettingSource, SettingSources
from timApp.document.specialnames import DEFAULT_PREAMBLE_DOC
from timApp.document.usercontext import UserContext
from timApp.document.viewcontext import ViewContext, default_view_ctx
from timApp.document.yamlblock import YamlBlock
from timApp.timdb.exceptions import TimDbException, InvalidReferenceException
from tim_common.dumboclient import MathType, DumboOptions, InputFormat
from tim_common.markupmodels import AnswerBrowserInfo
from tim_common.marshmallow_dataclass import field_for_schema

if TYPE_CHECKING:
    from timApp.document.document import Document
    from timApp.user.preferences import BookmarkCollection

RECURSIVE_SETTINGS_VALUE = "rec"


@dataclass
class MinimalVisibilitySettings:
    exam_mode: bool = False
    hide_sidemenu: bool = False
    useLoginCodes: bool = False
    loginMessage: str | None = None


def get_minimal_visibility_settings(item: Optional["Document"]):
    if not item:
        return MinimalVisibilitySettings()
    settings = item.get_settings()
    return MinimalVisibilitySettings(
        exam_mode=settings.exam_mode() is not None,
        hide_sidemenu=settings.hide_sidemenu() is not None,
        useLoginCodes=settings.use_login_codes(),
        loginMessage=settings.login_message(),
    )


UrlMacroMap = dict[str, Union[int, float, str]]


@dataclass
class GroupSelfJoinSettings:
    class Meta:
        unknown = EXCLUDE

    canJoin: bool = False
    canLeave: bool = False
    course: bool = False

    @staticmethod
    @functools.cache
    def default() -> "GroupSelfJoinSettings":
        return GroupSelfJoinSettings()


@dataclass
class IdeDocument:
    path: str


DISABLE_ANSWER_REVIEW_MODE = "answer_review"

# Change the following if the calculation method of the HTML cache changes.
HASH_SYSTEM_VERSION = "0.1"

MacroInfoCacheKey = tuple[ViewContext, tuple[int, int] | None]


# TODO: Start moving DocSettings keys to this dataclass
@dataclass
class DocSettingTypes:
    themes: list[str]
    override_user_themes: bool
    hide_sidemenu: str | None
    hide_editmenu: str | None
    answer_submit_time_tolerance: int
    scoreboard_docs: list[str]
    show_scoreboard: bool
    hideBrowser: bool
    autocounters: dict[str, Any]
    macros: dict[str, Any]
    texmacros: dict[str, Any]
    urlmacros: UrlMacroMap
    rndmacros: dict[str, str]
    fieldmacros: list[str]
    cache: bool
    peer_review: bool
    peer_review_count: int
    access_denied_message: str
    disable_answer: str
    smart_punct: bool
    slide_themes: list[str]
    slide_size: tuple[int, int]
    allow_url_permission_edits: bool
    additional_angular_modules: list[str]
    exam_mode: str
    exam_mode_themes: list[str]
    hide_readmarks: bool
    sync_answerbrowsers: bool
    peer_review_start: datetime
    peer_review_stop: datetime
    peer_review_allow_invalid: bool
    anonymize_reviewers: str
    answerBrowser: AnswerBrowserInfo
    groupSelfJoin: GroupSelfJoinSettings
    showValidAnswersOnly: bool
    manageKey: str
    anonymous_login: bool
    basicChangeNotifications: bool
    extraPreambles: list[str] | str | None
    lazyAnswers: bool
    uiLangOverride: str
    allowedDocsettingMacroAttributes: list[str] | str
    need_view_for_answers: bool
    ideCourse: list[IdeDocument]
    loginCodes: bool
    loginMessage: str
    customIndex: list[tuple[Any, Any]]
    extraGroupPreambleFolder: str | None
    showSettingsTypes: list[str]
    macro_lstrip_blocks: bool
    macro_trim_blocks: bool
    edit_buttons: dict[str, list[dict[str, Any]] | str]
    __static_macros: dict[str, Any]
    __static_macros_hash: str


doc_setting_type_hints = get_type_hints(DocSettingTypes)

doc_setting_field_map: dict[str, Field] = {
    f.name: field_for_schema(doc_setting_type_hints[f.name])
    for f in fields(DocSettingTypes)
}

T = TypeVar("T")


class DocSettings:
    global_plugin_attrs_key = "global_plugin_attrs"
    css_key = "css"
    globalmacros_key = "globalmacros"
    doctexmacros_key = "doctexmacros"
    macro_delimiter_key = "macro_delimiter"
    source_document_key = "source_document"
    autocounters_key = "autocounters"
    auto_number_headings_key = "auto_number_headings"
    auto_number_start_key = "auto_number_start"
    heading_format_key = "heading_format"
    heading_ref_format_key = "heading_ref_format"
    show_task_summary_key = "show_task_summary"
    no_question_auto_numbering_key = "no_question_auto_numbering"
    slide_background_url_key = "slide_background_url"
    slide_background_color_key = "slide_background_color"
    bookmark_key = "bookmarks"
    lazy_key = "lazy"
    hide_links_key = "hide_links"
    pars_only_key = "pars_only"
    hide_top_buttons_key = "hide_top_buttons"
    point_sum_rule_key = "point_sum_rule"
    max_points_key = "max_points"
    nomacros_key = "nomacros"
    texplain_key = "texplain"
    allow_texplain_macros_key = "allow_texplain_macros"
    textplain_key = "textplain"
    live_updates_key = "live_updates"
    plugin_md_key = "plugin_md"
    print_settings_key = "print_settings"
    preamble_key = "preamble"
    show_authors_key = "show_authors"
    par_author_only_edit_key = "parAuthorOnlyEdit"
    read_expiry_key = "read_expiry"
    add_par_button_text_key = "add_par_button_text"
    mathtype_key = "math_type"
    math_preamble_key = "math_preamble"
    input_format_key = "input_format"
    memo_minutes_key = "memo_minutes"
    comments_key = "comments"
    course_group_key = "course_group"
    charmacros_key = "charmacros"
    postcharmacros_key = "postcharmacros"
    rndmacros_key = "rndmacros"
    sisu_require_manual_enroll_key = "sisu_require_manual_enroll"
    course_allow_manual_enroll_key = "course_allow_manual_enroll"
    show_velps_key = "show_velps"
    group_key = "group"
    groups_key = "groups"
    allow_self_confirm_from_key = "allow_self_confirm_from"
    auto_confirm_key = "auto_confirm"
    expire_next_doc_message_key = "expire_next_doc_message"
    answer_grace_period_key = "answer_grace_period"
    edit_buttons_key = "edit_buttons"

    @property
    def has_unresolved_macros(self) -> bool:
        """Returns True if any macro in the settings still contains unresolved placeholders."""
        return self.__yaml_block.has_unresolved_macros

    @classmethod
    def from_paragraph(cls, par: DocParagraph) -> "DocSettings":
        """Constructs DocSettings from the given DocParagraph.

        :param par: The DocParagraph to extract settings from.
        :return: The DocSettings object.

        """
        if not par.is_setting():
            raise TimDbException(f"Not a settings paragraph: {par.get_id()}")
        try:
            yaml_vals = DocSettings.parse_values(par)
        except yaml.YAMLError as e:
            raise TimDbException(f"Invalid YAML: {e}")
        except Exception as e:
            raise TimDbException(f"Invalid YAML: {e}")
        else:
            return DocSettings(par.doc, settings_dict=yaml_vals)

    def check_recursive_settings(self):
        d = self.get_yaml_block()
        rec = d.pop_recursive_settings()
        if not rec:
            return
        ds = self.doc.get_settings()
        settings = DocSettings(self.doc, ds.get_yaml_block())
        if rec:
            settings.do_recursive_settings([[rec]])

    def do_recursive_settings(self, rec_settings: list[list[dict[str, Any]]]):
        delim = self.get_macro_delimiter()
        env = TimRecursiveSettingsEnvironment(macro_delimiter=delim)
        doc_macros = MacroInfo.get_doc_related_macros(self.doc)

        base_settings = self.__yaml_block
        current_settings = base_settings
        known_charmacros: dict[str, str] = dict(base_settings.get("charmacros") or {})
        charmacro_sources: dict[str, SettingSources] = {}
        changes = True
        loops = 0
        all_errors: list[str] = []

        while changes and loops < 10:
            changes = False
            loops += 1
            iter_settings = base_settings
            macros = current_settings.get("macros")
            if not isinstance(macros, dict):
                macros = {}

            # Strip globalmacros so ADDFOREVERY is not prepended during recursive settings evaluation
            eval_yaml = YamlBlock(
                {
                    k: v
                    for k, v in current_settings.values.items()
                    if k != "globalmacros"
                }
            )
            eval_settings = DocSettings(self.doc, eval_yaml)

            for rec_sets in rec_settings:
                for rec_set in rec_sets:
                    try:
                        yml = rec_set.get("yaml")
                        if not yml:
                            continue
                        yml = expand_macros(
                            yml,
                            doc_macros | macros,
                            eval_settings,
                            env,
                        )
                        if yml != rec_set.get("prevyaml", ""):
                            changes = True
                            rec_set["prevyaml"] = yml
                    except Exception as e:
                        err = str(e)
                        if err not in all_errors:
                            all_errors.append(err)
                        continue

                    try:
                        new_settings = YamlBlock.from_markdown(yml)
                        charmacros = new_settings.get("charmacros", None)
                        if charmacros:
                            charmacros = {k: v for k, v in charmacros.items() if k != v}
                            known_charmacros.update(charmacros)
                            new_settings["charmacros"] = charmacros

                        source = rec_set.get("source")
                        if source:
                            new_settings.set_source(source)
                            for k, v in (charmacros or {}).items():
                                charmacro_sources[k] = SettingSources.of_value(
                                    v, source
                                )

                        iter_settings = iter_settings.merge_with(new_settings)
                    except Exception as e:
                        err = str(e)
                        if err not in all_errors:
                            all_errors.append(err)

            if known_charmacros:
                iter_settings["charmacros"] = dict(known_charmacros)
                # A char macro of an earlier round may be missing from this one.
                if iter_settings.sources is not None:
                    known_sources = iter_settings.sources.child("charmacros").children
                    for k, char_source in charmacro_sources.items():
                        known_sources.setdefault(k, char_source)
            current_settings = iter_settings
            self.__yaml_block = current_settings

        final_macros = self.__yaml_block.get("macros")
        if final_macros is not None:
            self.__yaml_block.has_unresolved_macros = has_unresolved_macros(
                final_macros, env
            )

        if all_errors:
            raise TimDbException(f"Recursive calculation error: {' '.join(all_errors)}")

    @staticmethod
    def parse_values(par: DocParagraph) -> YamlBlock:
        # Without conflict notes: the version in force until it is resolved.
        md = par.get_markdown_without_conflict_notes()
        hashkey = hashfunc(md)
        if par.get_attr("settings", "") == RECURSIVE_SETTINGS_VALUE:
            ret = YamlBlock()
            ret.set_recursive_settings({"yaml": md})
        else:
            ret = YamlBlock.from_markdown(md)
        ret.settings_hash = hashkey
        return ret

    def get_setting_or_default(self, name: str, default: T) -> T:
        try:
            return doc_setting_field_map[name].deserialize(self.__yaml_block.get(name))
        except ValidationError:
            return default

    def __init__(self, doc: "Document", settings_dict: YamlBlock | None = None):
        self.doc = doc
        self.__yaml_block = settings_dict if settings_dict else YamlBlock()
        self.macroinfo_cache: dict[MacroInfoCacheKey, MacroInfo] = {}
        self._normal_par_cache_key_hash = None
        self._static_macros_cache = {}
        self._static_macros_pum_cache = {}
        self._static_macros_hash_cache = None

    @property
    def settings_hash(self) -> str:
        return self.__yaml_block.settings_hash

    def to_paragraph(self) -> DocParagraph:
        text = "```\n" + self.__yaml_block.to_markdown() + "\n```"
        return DocParagraph.create(self.doc, md=text, attrs={"settings": ""})

    def get_yaml_block(self) -> YamlBlock:
        return self.__yaml_block

    def get_safe_dict(self) -> dict:
        """
        Returns a dictionary representation of the settings that is safe to expose to the browser.
        Any sensitive information (macros, globalmacros) is left out.
        :return: Browser-safe dictionary representation of the settings.
        """
        result = dict(self.__yaml_block.values)
        result.pop("macros", None)
        result.pop("globalmacros", None)
        result.pop("manageKey", None)
        return result

    def global_plugin_attrs(self) -> dict:
        return self.__yaml_block.get(self.global_plugin_attrs_key, {})

    def css(self):
        return self.__yaml_block.get(self.css_key)

    def get_macroinfo(
        self, view_ctx: ViewContext, user_ctx: UserContext | None = None
    ) -> MacroInfo:
        cache_key = (
            view_ctx,
            (user_ctx.user.id, user_ctx.logged_user.id) if user_ctx else None,
        )
        cached: MacroInfo | None = self.macroinfo_cache.get(cache_key)
        if cached is not None:
            return cached
        mi = MacroInfo(
            view_ctx,
            self.doc,
            macro_map=self.get_setting_or_default("macros", {}),
            macro_delimiter=self.get_macro_delimiter(),
            user_ctx=user_ctx,
        )
        self.macroinfo_cache[cache_key] = mi
        # We resolve field macros after caching because resolving field macros may require
        #  calling get_macroinfo
        #  (get_macroinfo->
        #    with_field_macros->
        #    get_fields_and_users->
        #    CachedPluginFinder.find->
        #    find_plugin_from_document->
        #    maybe_get_plugin_from_par->get_macroinfo)
        # FIXME: with_field_macros should preferably resolve fields without relying on resolving other macros
        #  This requires resolving the JSON schema for the answer in some other way
        return mi.with_field_macros()

    def get_texmacroinfo(
        self, view_ctx: ViewContext, user_ctx: UserContext | None = None
    ) -> MacroInfo:
        return MacroInfo(
            view_ctx,
            self.doc,
            macro_map=self.get_setting_or_default("texmacros", {}),
            macro_delimiter=self.get_macro_delimiter(),
            user_ctx=user_ctx,
        ).with_field_macros()

    def get_macro_delimiter(self) -> str:
        return self.__yaml_block.get(self.macro_delimiter_key, "%%")

    def get_globalmacros(self) -> dict[str, str]:
        return self.__yaml_block.get(self.globalmacros_key, {})

    def get_doctexmacros(self) -> str:
        return self.__yaml_block.get(self.doctexmacros_key, "")

    def auto_number_questions(self) -> bool:
        return self.__yaml_block.get(self.no_question_auto_numbering_key, False)

    def get_source_document(self) -> int | None:
        return self.__yaml_block.get(self.source_document_key)

    def get_slide_background_url(self, default=None) -> str | None:
        return self.__yaml_block.get(self.slide_background_url_key, default)

    def get_slide_background_color(self, default=None) -> str | None:
        return self.__yaml_block.get(self.slide_background_color_key, default)

    def get_bookmarks(self) -> "BookmarkCollection":
        return self.__yaml_block.get(self.bookmark_key, [])

    def get_print_settings(self, default=None):
        if default is None:
            default = []
        return self.__yaml_block.get(self.print_settings_key, default)

    def course_group(self):
        return self.__yaml_block.get(self.course_group_key)

    def lazy(self, default=False):
        return self.__yaml_block.get(self.lazy_key, default)

    def set_bookmarks(self, bookmarks: list[dict]):
        self.__yaml_block[self.bookmark_key] = bookmarks

    def set_source_document(self, source_docid: int | None):
        self.__yaml_block[self.source_document_key] = source_docid

    def auto_number_headings(self) -> int:
        return self.__yaml_block.get(self.auto_number_headings_key, 0)

    def autocounters(self) -> dict:
        return self.__yaml_block.get(self.autocounters_key, {})

    def show_velps(self) -> bool:
        res = self.__yaml_block.get(self.show_velps_key, True)
        return res

    def groups(self) -> list[str] | None:
        g = self.__yaml_block.get(self.group_key, None)
        if g is not None and not isinstance(g, str):
            raise ValueError(f"The setting 'group' must be a string, not {type(g)}")
        res = self.__yaml_block.get(self.groups_key, None)
        if res is None:
            return [g] if g else None
        if not (isinstance(res, list) and all(isinstance(e, str) for e in res)):
            raise ValueError(f"The setting 'groups' must be a list of strings")
        elif g:
            return list(set([g] + res))
        return list(set(res))

    def auto_number_start(self) -> dict[int, int]:
        result = {1: 0, 2: 0, 3: 0, 4: 0, 5: 0, 6: 0}
        val = self.__yaml_block.get(self.auto_number_start_key)
        if isinstance(val, int):
            result[1] = val
        if isinstance(val, dict):
            for k in result.keys():
                new_val = val.get(k, None)
                if isinstance(new_val, int):
                    result[k] = new_val
        return result

    def heading_format_ret(self, defaults, format_key):
        hformat = self.__yaml_block.get(format_key)
        if hformat is None:
            return defaults
        return {
            1: hformat.get(1, defaults[1]),
            2: hformat.get(2, defaults[2]),
            3: hformat.get(3, defaults[3]),
            4: hformat.get(4, defaults[4]),
            5: hformat.get(5, defaults[5]),
            6: hformat.get(6, defaults[6]),
        }

    def heading_format(self) -> dict:
        level = self.auto_number_headings()
        defaults = {
            1: "{h1}. {text}",
            2: "{h1}.{h2} {text}",
            3: "{h1}.{h2}.{h3} {text}",
            4: "{h1}.{h2}.{h3}.{h4} {text}",
            5: "{h1}.{h2}.{h3}.{h4}.{h5} {text}",
            6: "{h1}.{h2}.{h3}.{h4}.{h5}.{h6} {text}",
        }
        if level == 2:
            defaults = {
                1: "{text}",
                2: "{h2}. {text}",
                3: "{h2}.{h3} {text}",
                4: "{h2}.{h3}.{h4} {text}",
                5: "{h2}.{h3}.{h4}.{h5} {text}",
                6: "{h2}.{h3}.{h4}.{h5}.{h6} {text}",
            }
        if level == 3:
            defaults = {
                1: "{text}",
                2: "{text}",
                3: "{h3}. {text}",
                4: "{h3}.{h4} {text}",
                5: "{h3}.{h4}.{h5} {text}",
                6: "{h3}.{h4}.{h5}.{h6} {text}",
            }
        if level == 4:
            defaults = {
                1: "{text}",
                2: "{text}",
                3: "{text}",
                4: "{h4}. {text}",
                5: "{h4}.{h5} {text}",
                6: "{h4}.{h5}.{h6} {text}",
            }
        return self.heading_format_ret(defaults, self.heading_format_key)

    def heading_ref_format(self) -> dict:
        level = self.auto_number_headings()
        defaults = {
            1: "{h1}",
            2: "{h1}.{h2}",
            3: "{h1}.{h2}.{h3}",
            4: "{h1}.{h2}.{h3}.{h4}",
            5: "{h1}.{h2}.{h3}.{h4}.{h5}",
            6: "{h1}.{h2}.{h3}.{h4}.{h5}.{h6}",
        }
        if level == 2:
            defaults = {
                1: "",
                2: "{h2}",
                3: "{h2}.{h3}",
                4: "{h2}.{h3}.{h4}",
                5: "{h2}.{h3}.{h4}.{h5}",
                6: "{h2}.{h3}.{h4}.{h5}.{h6}",
            }
        if level == 3:
            defaults = {
                1: "",
                2: "",
                3: "{h3}",
                4: "{h3}.{h4}",
                5: "{h3}.{h4}.{h5}",
                6: "{h3}.{h4}.{h5}.{h6}",
            }
        if level == 4:
            defaults = {
                1: "",
                2: "",
                3: "",
                4: "{h4}",
                5: "{h4}.{h5}",
                6: "{h4}.{h5}.{h6}",
            }
        return self.heading_format_ret(defaults, self.heading_ref_format_key)

    def show_task_summary(self, default=False) -> bool:
        return self.__yaml_block.get(self.show_task_summary_key, default)

    def hide_links(self, default=None):
        return self.__yaml_block.get(self.hide_links_key, default)

    def hide_top_buttons(self, default=None):
        return self.__yaml_block.get(self.hide_top_buttons_key, default)

    def pars_only(self, default=None):
        return self.__yaml_block.get(self.pars_only_key, default)

    def exam_mode(self) -> str | None:
        return self.get_setting_or_default("exam_mode", None)

    def exam_mode_themes(self) -> list[str]:
        return self.get_setting_or_default("exam_mode_themes", [])

    """
    # # Originally intended for a single recursive macro.
    def expand_rec_macros(self, s: str) -> str:
        if s.startswith("rec:"):
            s = s[4:]
            macroinfo = self.get_macroinfo(default_view_ctx)
            macros = macroinfo.get_macros()
            env = macroinfo.jinja_env
            s = expand_macros(s, macros, self, env)
        return s
    """

    def point_sum_rule(self, default=None) -> PointSumRule | None:
        psr_dict = self.__yaml_block.get(self.point_sum_rule_key, default)
        if not psr_dict:
            return None
        # noinspection PyBroadException
        try:
            return PointSumRule(psr_dict)
        except:
            return None

    def max_points(self, default=None):
        return self.__yaml_block.get(self.max_points_key, default)

    def live_updates(self, default=None):
        return self.__yaml_block.get(self.live_updates_key, default)

    def plugin_md(self, default=True) -> bool:
        return self.__yaml_block.get(self.plugin_md_key, default)

    def nomacros(self, default=False):
        nm = self.__yaml_block.get(self.nomacros_key, None)
        if nm is None:
            nm = self.get(self.texplain_key, None)
            if nm is None:
                nm = default
        return nm

    def get_charmacros(self, default=None):
        return self.__yaml_block.get(self.charmacros_key, default)

    def set_charmacros(self, charmacros: dict):
        self.__yaml_block[self.charmacros_key] = charmacros

    def preamble(self, default=DEFAULT_PREAMBLE_DOC):
        return self.__yaml_block.get(self.preamble_key, default)

    def get(self, key: str, default: Any = None) -> Any:
        return self.__yaml_block.get(key, default)

    def is_texplain(self):
        texplain = self.__yaml_block.get(self.texplain_key, False)
        return texplain

    def allow_texplain_macros(self):
        texplain_macros_allowed = self.__yaml_block.get(
            self.allow_texplain_macros_key, False
        )
        return texplain_macros_allowed

    def is_textplain(self) -> bool | str:
        """
        Tells whether the document is printed as text without converting it from Markdown.

        :return: True if the format is taken from the extension of the document,
            the format as text (for example "plain"), or False if the document is printed as usual.
        """
        textplain = self.__yaml_block.get(self.textplain_key, False)
        return textplain

    def show_authors(self, default: bool = False) -> bool:
        """
        Tells whether the authors are shown in some paragraphs.

        :param default: The value if the setting is missing.
        :return: Whether the authors are shown. See get_author_classes for where.
        """
        return bool(self.__yaml_block.get(self.show_authors_key, default))

    def get_author_classes(self) -> set[str] | None:
        """
        Get the classes of the paragraphs whose authors are shown.

        The setting show_authors is true, or the classes as a list or as text
        separated by commas.

        :return: The classes, or None if the setting does not limit the paragraphs.
        """
        value = self.__yaml_block.get(self.show_authors_key)
        if isinstance(value, str):
            value = value.replace(",", " ").split()
        if not isinstance(value, list) or value == ["true"]:
            return None
        return {str(name).strip().removeprefix(".") for name in value}

    def par_author_only_edit(self) -> str | None:
        """
        Tells who can edit a paragraph in addition to its authors.

        :return: Names of rights and groups separated by commas, as in the edit
            attribute of a paragraph, or None if the authors do not matter. The
            value true means owner.
        """
        value = self.__yaml_block.get(self.par_author_only_edit_key)
        if not value:
            return None
        if isinstance(value, list):
            return ",".join(str(name) for name in value)
        return "owner" if value is True else str(value)

    def read_expiry(self, default=timedelta(weeks=9999)) -> timedelta:
        r = self.__yaml_block.get(self.read_expiry_key)
        if not isinstance(r, int):
            return default
        return timedelta(minutes=r)

    def add_par_button_text(self, default="Add paragraph") -> str:
        return self.__yaml_block.get(self.add_par_button_text_key, default)

    def mathtype(self, default="mathjax") -> MathType:
        return MathType.from_string(self.__yaml_block.get(self.mathtype_key, default))

    def get_static_macros(self):
        """
        Get macros that are not dynamic, so remove
         - last_referrers
         - seed
         - rndmacros
         - urlmacros
        :return: static macros
        """
        if self._static_macros_cache:
            return self._static_macros_cache
        macroinfo = self.get_macroinfo(default_view_ctx)
        macros = macroinfo.get_macros()
        macros = {**macros, "last_referrers": [], "seed": 0}

        def clear_macros(macs):
            if not macs:
                return
            for k in macs:
                macros[k] = "¤"

        clear_macros(self.rndmacros())
        clear_macros(self.urlmacros())
        clear_macros(self.fieldmacros())

        self._static_macros_cache = macros
        return self._static_macros_cache

    def get_static_macros_optionally_preserving_user_macros(self, macroinfo: MacroInfo):
        static_macros = self.get_static_macros()
        if not macroinfo.preserve_user_macros:
            return static_macros
        if self._static_macros_pum_cache:
            return self._static_macros_pum_cache
        # static_macros_pum = deepcopy(static_macros)
        static_macros_pum = static_macros  # maybe enough to not deepcopy if we are careful to not modify the dict
        macroinfo.update_with_preserving_user_macros(static_macros_pum)
        self._static_macros_pum_cache = static_macros_pum
        return static_macros_pum

    def get_static_macros_hash(self):
        if self._static_macros_hash_cache:
            return self._static_macros_hash_cache
        macros = self.get_static_macros()
        macroinfo = self.get_macroinfo(default_view_ctx)
        charmacros = self.get_charmacros() or ""
        macro_delim = macroinfo.get_macro_delimiter()
        autocounters = self.autocounters()
        self._static_macros_hash_cache = hashfunc(
            f"{macros}{macro_delim}{charmacros}{self.auto_number_headings()}"
            f"{self.heading_format()}{self.mathtype()}{self.get_globalmacros()}"
            f"{self.preamble()}{self.input_format()}{self.smart_punct()}"
            f"{autocounters}{self.macro_lstrip_blocks()}{self.macro_trim_blocks()}"
        )
        return self._static_macros_hash_cache

    def get_normal_par_cache_key_hash(self):
        """
        Hash from important values that should be considered
        when caching the document. If any of these values change,
        the cache should be invalidated and recalculated.
        :return: hash value for important values for normal par
        """
        if not self._normal_par_cache_key_hash:
            self._normal_par_cache_key_hash = hashfunc(
                f"{HASH_SYSTEM_VERSION}"
                f"{self.autocounters()}{self.input_format()}{self.mathtype()}"
                f"{self.smart_punct()}"
                f"{self.macro_lstrip_blocks()}{self.macro_trim_blocks()}"
            )
        return self._normal_par_cache_key_hash

    def get_heading_par_cache_key_hash(self):
        """
        Hash for pars that have headings either in #-format or
        HTML <h?> format.
        :return: main hash for pars with headings
        """
        return hashfunc(
            f"{self.get_normal_par_cache_key_hash()}"
            f"{self.heading_format()}"
            f"{self.auto_number_headings()}"
            f"{self.auto_number_start()}"
        )

    def math_preamble(self):
        return self.__yaml_block.get(self.math_preamble_key, "")

    def input_format(self):
        return InputFormat.from_string(
            self.__yaml_block.get(self.input_format_key, "markdown")
        )

    def get_dumbo_options(self) -> DumboOptions:
        return DumboOptions(
            math_type=self.mathtype(),
            math_preamble=self.math_preamble(),
            input_format=self.input_format(),
            smart_punct=self.smart_punct(),
        )

    def memo_minutes_settings(self) -> dict | None:
        macros = self.__yaml_block.get("macros", {})
        if not isinstance(macros, dict):
            return None
        dates = macros.get("dates", None)
        knro = macros.get("knro", None)
        stampformat = macros.get("stampformat", None)
        if dates is None and knro is None and stampformat is None:
            return None
        return {"dates": dates, "knro": knro, "stampformat": stampformat}

    def memo_minutes(self) -> bool:
        return self.__yaml_block.get(self.memo_minutes_key, "")

    def comments(self) -> str:
        return self.__yaml_block.get(self.comments_key)

    def sisu_require_manual_enroll(self) -> bool:
        return self.__yaml_block.get(self.sisu_require_manual_enroll_key, False)

    def course_allow_manual_enroll(self) -> bool:
        return self.__yaml_block.get(self.course_allow_manual_enroll_key, False)

    def expire_next_doc_message(self):
        return self.__yaml_block.get(self.expire_next_doc_message_key)

    def allow_self_confirm_from(self):
        return self.__yaml_block.get(self.allow_self_confirm_from_key)

    def auto_confirm(self):
        return self.__yaml_block.get(self.auto_confirm_key)

    def answer_grace_period(self) -> timedelta:
        r = self.__yaml_block.get(self.answer_grace_period_key, 5)
        if not isinstance(r, int):
            return timedelta(minutes=5)
        return timedelta(minutes=r)

    def themes(self) -> list[str]:
        return self.get_setting_or_default("themes", [])

    def override_user_themes(self) -> bool:
        return self.get_setting_or_default("override_user_themes", False)

    def hide_sidemenu(self) -> str | None:
        return self.get_setting_or_default("hide_sidemenu", None)

    def hide_editmenu(self) -> str | None:
        return self.get_setting_or_default("hide_editmenu", None)

    def answer_submit_time_tolerance(self) -> timedelta:
        r = self.get_setting_or_default("answer_submit_time_tolerance", 1000)
        return timedelta(milliseconds=r if r >= 0 else 0)

    def scoreboard_docs(self) -> list[str]:
        return self.get_setting_or_default("scoreboard_docs", [])

    def show_scoreboard(self) -> bool:
        return self.get_setting_or_default("show_scoreboard", False)

    def show_valid_answers_only(self) -> bool:
        return self.get_setting_or_default("showValidAnswersOnly", False)

    def hide_browser(self) -> bool:
        return self.get_setting_or_default("hideBrowser", False)

    def urlmacros(self) -> UrlMacroMap:
        return self.get_setting_or_default("urlmacros", {})

    def rndmacros(self) -> dict[str, str]:
        return self.get_setting_or_default("rndmacros", {})

    def fieldmacros(self) -> list[str]:
        return self.get_setting_or_default("fieldmacros", [])

    def is_cached(self):
        from timApp.tim_app import app

        return self.get_setting_or_default(
            "cache", app.config["GLOBAL_DOCUMENT_CACHING"]
        )

    def hide_readmarks(self) -> bool:
        return self.get_setting_or_default("hide_readmarks", False)

    def anonymize_reviewers(self) -> str | None:
        return self.get_setting_or_default("anonymize_reviewers", None)

    def peer_review(self) -> bool:
        return self.get_setting_or_default("peer_review", False)

    def peer_review_count(self) -> int:
        return self.get_setting_or_default("peer_review_count", 1)

    def _get_datetime_option(self, key: str) -> datetime | None:
        # PyYAML already deserializes datetimes
        res = self.__yaml_block.get(key, None)
        if res is not None and not isinstance(res, datetime):
            res = self.get_setting_or_default(key, None)
        if res is None:
            return None
        return res.astimezone(timezone.utc)

    def peer_review_start(self) -> datetime | None:
        return self._get_datetime_option("peer_review_start")

    def peer_review_stop(self) -> datetime | None:
        return self._get_datetime_option("peer_review_stop")

    def peer_review_allow_invalid(self) -> bool | None:
        return self.get_setting_or_default("peer_review_allow_invalid", False)

    def access_denied_message(self) -> str | None:
        return self.get_setting_or_default("access_denied_message", None)

    def disable_answer(self) -> str | None:
        return self.get_setting_or_default("disable_answer", None)

    def smart_punct(self) -> bool:
        return self.get_setting_or_default("smart_punct", False)

    def slide_themes(self) -> list[str]:
        return self.get_setting_or_default("slide_themes", ["jyu"])

    def slide_size(self) -> tuple[int, int]:
        return self.get_setting_or_default("slide_size", (960, 700))

    def sync_answerbrowsers(self) -> bool:
        return self.get_setting_or_default("sync_answerbrowsers", False)

    def allow_url_permission_edits(self) -> bool:
        return self.get_setting_or_default("allow_url_permission_edits", False)

    def additional_angular_modules(self) -> list[str]:
        return self.get_setting_or_default("additional_angular_modules", [])

    def is_style_document(self) -> bool:
        return self.get("description", None) is not None

    def group_self_join_info(self) -> GroupSelfJoinSettings:
        return self.get_setting_or_default(
            "groupSelfJoin", GroupSelfJoinSettings.default()
        )

    def manage_key(self) -> str | None:
        return self.get("manageKey", None)

    def anonymous_login(self) -> bool:
        return self.get_setting_or_default("anonymous_login", False)

    def send_basic_change_notifications(self) -> bool:
        return self.get_setting_or_default("basicChangeNotifications", False)

    def extra_preambles(self) -> list[str] | str | None:
        return self.get_setting_or_default("extraPreambles", None)

    def extra_group_preambles_folder(self) -> str | None:
        return self.get_setting_or_default("extraGroupPreambleFolder", None)

    def lazy_answers(self) -> bool:
        return self.get_setting_or_default("lazyAnswers", False)

    def ui_lang_override(self) -> str | None:
        return self.get_setting_or_default("uiLangOverride", None)

    def allowed_docsetting_macro_attributes(self) -> list[str] | str:
        return self.get_setting_or_default("allowedDocsettingMacroAttributes", [])

    def need_view_for_answers(self) -> bool:
        return self.get_setting_or_default("need_view_for_answers", False)

    def use_login_codes(self) -> bool:
        return self.get_setting_or_default("loginCodes", False)

    def ide_course(self) -> list[IdeDocument]:
        return self.get_setting_or_default("ideCourse", [])

    def login_message(self) -> str | None:
        return self.get_setting_or_default("loginMessage", None)

    def custom_index(self) -> list[tuple[Any, Any]]:
        return self.get_setting_or_default("customIndex", [])

    def show_settings_types(self) -> set[str]:
        return set(self.get_setting_or_default("showSettingsTypes", []))

    def macro_lstrip_blocks(self) -> bool:
        return self.get_setting_or_default("macro_lstrip_blocks", True)

    def macro_trim_blocks(self) -> bool:
        return self.get_setting_or_default("macro_trim_blocks", True)

    def get_edit_buttons(self) -> dict[str, list[dict[str, Any]]]:
        """
        Get the buttons that are added to blocks, such as the messages of a chat.

        :return: The buttons by the class of the blocks that have them. The browser has
            the same rule for the value "default" in getButtonGroup.
        """
        groups = self.get_setting_or_default("edit_buttons", {}) or {}
        usual = [
            {"action": "add_below", "place": "level_last"},
            {"action": "edit"},
            {"action": "delete"},
        ]
        return {
            name: usual if isinstance(buttons, str) else buttons
            for name, buttons in groups.items()
            if buttons == "default" or not isinstance(buttons, str)
        }


def resolve_settings_for_pars(
    pars: Iterable[DocParagraph], with_sources: bool = False
) -> YamlBlock:
    """
    Merges the settings of the settings blocks.

    :param pars: The settings blocks.
    :param with_sources: Whether to keep track of which block each value comes from.
    :return: The merged settings.
    """
    result, _ = __resolve_final_settings_impl(pars, with_sources)
    return result


def _set_block_source(
    settings: YamlBlock, par: DocParagraph, via: BlockRef | None
) -> None:
    """
    Marks the settings to come from the settings block.

    :param settings: The settings of the block.
    :param par: The settings block.
    :param via: The block that refers to the settings block, if any.
    """
    # The document of a dereferenced block may be the one that has the reference.
    origin = par.ref_chain or par
    block = BlockRef(origin.get_doc_id(), origin.get_id())
    settings.set_source(SettingSource(block, via))


def __resolve_final_settings_impl(
    pars: Iterable[DocParagraph],
    with_sources: bool = False,
    via: BlockRef | None = None,
) -> tuple[YamlBlock, bool]:
    """
    If settings par, gets the setting dict.  If recursive settimgs par,
    gets the Markdown and returns it as a dict under
    the key "recursive_settings".  If reference par, resolves the reference
    and gets the settings from there.
    If translation or citation par, first tries to get settings
    from the par itself and then resolves reference and
    gets settings from there.  Returns the merged settings from all pars and whether any settings were found.
    :param pars: paragraphs to resolve settings for
    :param with_sources: whether to keep track of which block each value comes from
    :param via: the block whose reference gave the paragraphs, if any
    :return: settings dict and true if had settings in any of pars.
    """
    result = YamlBlock()
    had_settings = False
    rec_settings = []
    for curr in pars:

        def add_to_result_and_rec(local_settings: DocSettings | None):
            nonlocal result
            nonlocal had_settings
            if not local_settings:
                return
            d = local_settings.get_yaml_block()
            rec = d.pop_recursive_settings()
            if rec:
                rec_settings.append(rec)
            result = result.merge_with(d, combine=True)
            had_settings = True

        if not curr.is_setting():
            break
        if not curr.is_reference():
            try:
                settings = DocSettings.from_paragraph(curr)
            except TimDbException:
                break
            if with_sources:
                _set_block_source(settings.get_yaml_block(), curr, via)
            add_to_result_and_rec(settings)
        else:
            curr_own_settings = None

            is_tr_or_cit = curr.is_translation() or curr.is_citation()
            curr_settings = DocSettings.from_paragraph(curr)
            if is_tr_or_cit and curr_settings:
                try:
                    curr_own_settings = curr_settings.get_yaml_block()
                except TimDbException:
                    curr_own_settings = YamlBlock()
                if with_sources:
                    _set_block_source(curr_own_settings, curr, via)

            # We temporarily pretend that this isn't a translated paragraph
            # so that we always get the original markdown.
            attrs = dict(curr.attrs)
            curr.set_attr("r", None)
            try:
                refs = curr.get_referenced_pars(
                    blind_settings=False
                )  # Don't blind when resolving and parsing settings
            except InvalidReferenceException:
                break
            finally:
                # Also the order must stay, as the paragraph may be exported.
                curr.attrs.clear()
                curr.attrs.update(attrs)
                curr.set_attr("r", attrs.get("r"))
            ref_settings, ref_had_settings = __resolve_final_settings_impl(
                refs, with_sources, via or BlockRef(curr.get_doc_id(), curr.get_id())
            )
            if ref_had_settings:
                recursive = ref_settings.pop_recursive_settings()
                if recursive:
                    rec_settings.append(recursive)
                result = result.merge_with(ref_settings, combine=True)
                had_settings = True
                if is_tr_or_cit and curr_own_settings:
                    recursive = curr_own_settings.pop_recursive_settings()
                    if recursive:
                        rec_settings.append(recursive)
                    result = result.merge_with(curr_own_settings, combine=True)
            else:
                break
    result.set_recursive_settings(rec_settings)
    return result, had_settings
