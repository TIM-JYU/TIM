from __future__ import annotations

import json
import os
import shutil
from dataclasses import dataclass
from datetime import datetime, timezone
from difflib import SequenceMatcher
from pathlib import Path
from tempfile import mkstemp
from typing import Iterable, Generator, Optional, NoReturn
from typing import TYPE_CHECKING

from filelock import FileLock, BaseFileLock
from flask import has_request_context, request
from lxml import etree, html

from timApp.document.changelog import Changelog
from timApp.document.changelogentry import ChangelogEntry, OperationType
from timApp.document.docparagraph import DocParagraph
from timApp.document.docsettings import DocSettings, resolve_settings_for_pars
from timApp.document.documentparser import DocumentParser
from timApp.document.documentparseroptions import DocumentParserOptions
from timApp.document.documentwriter import DocumentWriter
from timApp.document.editing.documenteditresult import DocumentEditResult
from timApp.document.exceptions import DocExistsError, ValidationException
from timApp.document.preloadoption import PreloadOption
from timApp.document.randutils import random_id
from timApp.document.validationresult import (
    ValidationResult,
    DoValidation,
    list_to_html,
    clean,
)
from timApp.document.version import Version
from timApp.document.viewcontext import ViewContext, default_view_ctx
from timApp.document.yamlblock import YamlBlock
from timApp.timdb.exceptions import (
    TimDbException,
    PreambleException,
    InvalidReferenceException,
)
from timApp.util.logger import log_error
from timApp.util.utils import (
    get_error_html,
    trim_markdown,
    cache_folder_path,
    add_g_error,
)
from tim_common.html_sanitize import presanitize_html_body

if TYPE_CHECKING:
    from timApp.document.docinfo import DocInfo


def par_list_to_text(sect: list[DocParagraph], export_hashes=False):
    return DocumentWriter(
        [par.dict() for par in sect], export_hashes=export_hashes
    ).get_text()


MAX_CHANGES_PER_SAVE = 50
"""How many changes are read on average for each save of the history at most."""

MISSING_AREA_END_PAR_ID = "MISSING_END"
"""
Name for pseudo-paragraph that indicates the end of an area that goes to the end of the document.
If you change this, also change the same constant in timApp/static/stylesheets/stylesheet.scss
"""

AREA_NAME_FOR_WHOLE_DOCUMENT = "ALL"
"""
Name for pseudo-area that indicates the whole document.
This can still be used as an area name in addition to its special meaning.
"""


# noinspection DuplicatedCode
def get_p_as_docline(p: DocParagraph) -> str:
    return p.get_id() + "/" + p.get_hash() + "\n"


def find_par_id_from_doc_lines(lines: list[str], par_id: str, start: int = 0) -> int:
    """
    Finds the index of the line that starts with the given par_id.
    :param lines: Doc file lines to search through.
    :param par_id: paragraph id to find. The line must start with par_id followed by a slash, e.g. "p1/".
    :param start:
    :return:
    """
    return next(
        (
            i
            for i, line in enumerate(lines[start:], start=start)
            if line.startswith(par_id)
        ),
        -1,
    )


class Document:
    def __init__(
        self,
        doc_id: int,
        modifier_group_id: int | None = 0,
        preload_option: PreloadOption = PreloadOption.none,
    ):
        self.doc_id = doc_id
        self.modifier_group_id = modifier_group_id
        self.version = None
        self.user = None

        self.preload_option = preload_option
        # Used to cache paragraphs in memory on request so the pars don't have to be read from disk in every for loop
        self.par_cache: list[DocParagraph] | None = None
        # List of par ids - it is much faster to load only ids and sometimes full pars are not needed
        self.par_ids: list[str] | None = None
        # List of corresponding hashes
        self.par_hashes: list[str] | None = None
        # Whether par_cache is incomplete -
        # this is the case when insert_temporary_pars
        # is called with PreloadOption.none
        self.is_incomplete_cache: bool = False
        # Whether the document exists on disk.
        self.__exists: bool | None = None
        # Cache for the original document.
        self.source_doc: Document | None = None
        # Cache for document settings.
        self.settings_cache: DocSettings | None = None
        # The corresponding DocInfo object.
        self.docinfo: Optional["DocInfo"] = None
        # Cache for own settings; see get_own_settings
        self.own_settings = None
        # Whether preamble has been loaded
        self.preamble_included = False
        # Cache for documents that are referenced by this document
        self.ref_doc_cache: dict[str, Document] = {}
        # Cache for single paragraphs
        self.single_par_cache: dict[str, DocParagraph] = {}
        # Used for accessing previous/next paragraphs quickly based on id
        self.par_map = None
        # List of preamble pars if they have been inserted
        self.preamble_pars = None

        self.vr: ValidationResult | None = None

    @property
    def id(self):
        return self.doc_id

    @classmethod
    def get_documents_dir(cls) -> Path:
        from timApp.timdb.dbaccess import get_files_path

        return get_files_path() / "docs"

    def get_doc_dir(self) -> Path:
        return self.get_documents_dir() / str(self.doc_id)

    def __repr__(self):
        return f"Document(id={self.doc_id})"

    def __iter__(
        self,
    ) -> DocParagraphIter | CacheIterator | ParallelParagraphIter:
        if self.par_cache is None:
            return get_par_iterator(self)
        else:
            return CacheIterator(self.par_cache.__iter__())

    @classmethod
    def __get_largest_file_number(cls, path: Path, default=None) -> int:
        if not path.exists():
            return default

        largest = -1
        for name in os.listdir(path):
            try:
                largest = max(largest, int(name))
            except ValueError:
                pass
        return largest if largest > -1 else default

    @classmethod
    def version_exists(cls, doc_id: int, doc_ver: Version) -> bool:
        """Checks if a document version exists.

        :param doc_id: Document id.
        :param doc_ver: Document version.
        :return: Boolean.

        """
        return (
            cls.get_documents_dir() / str(doc_id) / str(doc_ver[0]) / str(doc_ver[1])
        ).is_file()

    def __update_par_map(self):
        self.par_map = {}
        for i in range(0, len(self.par_cache)):
            curr_p = self.par_cache[i]
            prev_p = self.par_cache[i - 1] if i > 0 else None
            next_p = self.par_cache[i + 1] if i + 1 < len(self.par_cache) else None
            self.par_map[curr_p.get_id()] = {"p": prev_p, "n": next_p, "c": curr_p}
        self.par_ids = [par.get_id() for par in self.par_cache]
        self.par_hashes = [par.get_hash() for par in self.par_cache]
        if not self.is_incomplete_cache:
            self.single_par_cache.update({p.get_id(): p for p in self.par_cache})

    def load_pars(self):
        """Loads the paragraphs from disk to memory so that subsequent iterations for the Document are faster."""
        self.par_cache = [par for par in self]
        self.__update_par_map()

    def ensure_pars_loaded(self):
        if self.par_map is None:
            self.load_pars()

    def get_previous_par(
        self, par: DocParagraph, get_last_if_no_prev=False
    ) -> DocParagraph | None:
        return self.get_previous_par_by_id(par.get_id(), get_last_if_no_prev)

    def get_previous_par_by_id(
        self, par_id: str, get_last_if_no_prev=False
    ) -> DocParagraph | None:
        if self.preload_option == PreloadOption.all:
            self.ensure_pars_loaded()
        else:
            if self.par_map is not None:
                pass
            else:
                self.ensure_par_ids_loaded()
                try:
                    i = self.par_ids.index(par_id) - 1
                except ValueError:
                    return (
                        self.get_paragraph(self.par_ids[-1])
                        if self.par_ids and get_last_if_no_prev
                        else None
                    )
                return (
                    self.get_paragraph(self.par_ids[i])
                    if i >= 0 or get_last_if_no_prev
                    else None
                )
        prev = self.par_map.get(par_id)
        result = None
        if prev:
            result = prev["p"]
        if get_last_if_no_prev:
            result = self.par_cache[-1] if self.par_cache else None
        return result

    def get_pars_till(self, par):
        pars = []
        i = self.__iter__()
        try:
            while True:
                p = next(i)
                pars.append(p)
                if par.get_id() == p.get_id():
                    break
        except StopIteration:
            pass

        # TODO: improve this
        # 'i' might be a ListIterator or DocParagraphIter depending on whether the pars were cached
        try:
            i.close()
        except AttributeError:
            pass
        return pars

    def add_setting(self, key: str, value) -> None:
        pars = list(self.get_settings_pars())
        if not pars:
            current_settings = {}
        else:
            current_settings = DocSettings.from_paragraph(pars[-1]).get_yaml_block()
        current_settings[key] = value
        self.set_settings(current_settings)

    def get_settings_pars(self) -> Generator[DocParagraph, None, None]:
        self.ensure_par_ids_loaded()
        for p_id in self.get_par_ids(no_preamble=True):
            curr = self.get_paragraph(p_id)
            if curr.is_setting():
                yield curr
            else:
                break

    def set_settings(self, settings: dict | YamlBlock, force_new_par: bool = False):
        first_par = None
        self.ensure_par_ids_loaded()
        if self.par_ids:
            first_par = self.get_paragraph(self.par_ids[0])
        last_settings_par = None
        settings_pars = list(self.get_settings_pars())
        if settings_pars:
            last_settings_par = settings_pars[-1]
        if not isinstance(settings, YamlBlock):
            assert isinstance(settings, dict)
            settings = YamlBlock(values=settings)
        new_par = DocSettings(self, settings).to_paragraph()
        if first_par is None:
            self.add_paragraph_obj(new_par)
        else:
            if last_settings_par is None:
                self.insert_paragraph_obj(new_par, insert_before_id=first_par.get_id())
            else:
                if not last_settings_par.is_reference() and not force_new_par:
                    self.modify_paragraph_obj(last_settings_par.get_id(), new_par)
                else:
                    self.insert_paragraph_obj(
                        new_par, insert_after_id=last_settings_par.get_id()
                    )

    def get_tasks(self) -> Generator[DocParagraph, None, None]:
        for p in self.get_dereferenced_paragraphs(default_view_ctx):
            if p.is_task():
                yield p

    def get_lock(self) -> BaseFileLock:
        return FileLock(f"/tmp/doc_{self.doc_id}_lock")

    def get_own_settings(self) -> YamlBlock:
        """Returns the settings for this document excluding any preamble documents."""
        if self.own_settings is None:
            self.ensure_par_ids_loaded()
            self.own_settings = resolve_settings_for_pars(self.get_settings_pars())
        return self.own_settings

    def get_settings(self, show_errors: bool = False) -> DocSettings:
        cached = self.settings_cache
        if cached:
            return cached
        settings, complete = self._merge_settings(self.get_own_settings(), show_errors)
        if complete:
            self.settings_cache = settings
        return settings

    def get_settings_with_sources(self) -> DocSettings:
        """
        Gets the settings so that they also tell which block each value comes from.

        The blocks are read again, because the cached settings do not have the
        sources, and the recursive settings are gone from them after the first
        use. The result is not cached, so the normal settings stay as they are.

        :return: The settings, whose YAML block has the sources. If recursive
            settings have errors, those that could be calculated.
        """
        self.ensure_par_ids_loaded()
        own_settings = resolve_settings_for_pars(
            self.get_settings_pars(), with_sources=True
        )
        settings, _ = self._merge_settings(own_settings, with_sources=True)
        return settings

    def _merge_settings(
        self,
        settings_block: YamlBlock,
        show_errors: bool = False,
        with_sources: bool = False,
    ) -> tuple[DocSettings, bool]:
        """
        Merges the settings of the preambles and the own settings of the document.

        :param settings_block: The own settings of the document.
        :param show_errors: Whether to raise the errors of recursive settings.
        :param with_sources: Whether to keep track of the blocks of the values.
        :return: The settings, and whether they were calculated without errors.
        :raises TimDbException: If show_errors is set and recursive settings have errors.
        """
        own_rec_settings = settings_block.pop_recursive_settings()
        rec_settings = []
        final_settings = YamlBlock()
        preambles = self.get_docinfo().get_preamble_docs()
        for p in preambles:
            pre_settings = resolve_settings_for_pars(
                p.document.get_settings_pars(), with_sources
            )
            rec = pre_settings.pop_recursive_settings()
            if rec:
                rec_settings.append(rec)
            final_settings = final_settings.merge_with(pre_settings)
        final_settings = final_settings.merge_with(settings_block)
        if own_rec_settings:
            rec_settings.append(own_rec_settings)
        settings = DocSettings(self, settings_dict=final_settings)
        if rec_settings:
            try:
                settings.do_recursive_settings(rec_settings)
            except TimDbException as e:
                if show_errors:
                    raise TimDbException(e)
                return settings, False

        return settings, True

    def create(self, ignore_exists: bool = False):
        path = self.get_doc_dir()
        if not path.exists():
            path.mkdir(exist_ok=True, parents=True)
            self.__exists = None
        elif not ignore_exists:
            raise DocExistsError(self.doc_id)

    def exists(self) -> bool:
        if self.__exists is not None:
            return self.__exists
        ex = self.get_doc_dir().exists()
        self.__exists = ex
        return ex

    def export_markdown(
        self,
        export_hashes: bool = False,
        export_ids: bool = True,
        export_settings: bool = True,
        with_tl: bool = False,
        do_validation: DoValidation = DoValidation.NONE,
    ) -> str:
        pars = [par for par in self if not par.is_setting() or export_settings]
        if do_validation != DoValidation.NONE:
            dicts = [par.dict() for par in pars]
            vr = DocumentParser.do_validate_structure(dicts)
            err = vr.get_as_html()
            if err:
                self.vr = vr
                log_error(str(self.doc_id) + ": " + err)
        if with_tl:
            return "\n".join(
                [par.get_exported_markdown(export_ids=export_ids) for par in pars]
            )
        return DocumentWriter(
            [par.dict() for par in pars],
            export_hashes=export_hashes,
            export_ids=export_ids,
        ).get_text()

    def export_raw_data(self):
        """Exports the raw JSON data of paragraphs. Useful for debugging."""
        return [par.dict() for par in self]

    def export_section(
        self, par_id_start: str | None, par_id_end: str | None, export_hashes=False
    ) -> str:
        sect = self.get_section(par_id_start, par_id_end)
        return par_list_to_text(sect, export_hashes)

    def get_section(
        self, par_id_start: str | None, par_id_end: str | None
    ) -> list[DocParagraph]:
        if par_id_start is None and par_id_end is None:
            return []
        if par_id_start is None or par_id_end is None:
            raise TimDbException("Either of par_id_start and par_id_end was None")
        all_pars = [par for par in self]
        all_par_ids = [par.get_id() for par in all_pars]
        try:
            start_index = all_par_ids.index(par_id_start)
        except ValueError:
            return self.raise_not_found(par_id_start)
        if par_id_end == MISSING_AREA_END_PAR_ID:
            # par_id_end = par_id_start  # TODO: would it be better the last par?
            par_id_end = all_par_ids[-1]
        try:
            end_index = all_par_ids.index(par_id_end)
        except ValueError:
            return self.raise_not_found(par_id_end)
        if end_index < start_index:
            start_index, end_index = end_index, start_index
        return all_pars[start_index : end_index + 1]

    def text_to_paragraphs(
        self,
        text: str,
        break_on_elements: bool,
        do_validation: DoValidation = DoValidation.NONE,
    ) -> tuple[list[DocParagraph], ValidationResult]:
        options = DocumentParserOptions()
        options.break_on_code_block = break_on_elements
        options.break_on_header = break_on_elements
        options.break_on_normal = break_on_elements
        dp = DocumentParser(text, options)
        dp.add_missing_attributes()
        vr = ValidationResult()
        if do_validation != DoValidation.NONE:
            if do_validation == DoValidation.RAISE_END_OF_BLOCK:
                pars = dp.get_blocks()
                for par in pars:
                    if par.get("error"):
                        raise ValidationException(
                            f"Attributes at end of code block noticed in paragraph {clean(par.get('id'))}."
                        )
            else:
                vr = dp.validate_structure()
                # vr.raise_if_has_critical_issues()
                self.vr = vr
                if do_validation == DoValidation.EXCEPTION:
                    vr.raise_if_has_any_issues()
        blocks = [
            DocParagraph.create(
                doc=self,
                md=trim_markdown(par["md"]),
                attrs=par.get("attrs"),
                par_id=par["id"],
            )
            for par in dp.get_blocks()
        ]
        return blocks, vr

    @classmethod
    def remove(cls, doc_id: int, ignore_exists=False):
        """Removes the whole document.

        :param ignore_exists: do not raise error if document does not exist.
        :param doc_id: Document id to remove.
        :return:

        """
        d = Document(doc_id)
        if d.exists():
            shutil.rmtree(d.get_doc_dir())
        elif not ignore_exists:
            raise DocExistsError(doc_id)

    def get_version(self) -> Version:
        """Gets the latest version of the document as a major-minor tuple.

        :return: Latest version, or (-1, 0) if there isn't yet one.

        """
        if self.version is not None:
            return self.version
        basedir = self.get_doc_dir()
        major = self.__get_largest_file_number(basedir, default=0)
        minor = (
            0
            if major < 1
            else self.__get_largest_file_number(basedir / str(major), default=0)
        )
        self.version = major, minor
        return major, minor

    def get_id_version(self) -> tuple[int, int, int]:
        major, minor = self.get_version()
        return self.doc_id, major, minor

    def get_doc_version(self, version=None) -> Document:
        from timApp.document.documentversion import DocumentVersion

        return DocumentVersion(
            doc_id=self.doc_id,
            doc_ver=version if version else self.get_version(),
            modifier_group_id=self.modifier_group_id,
        )

    def get_version_path(self, ver: Version | None = None) -> Path:
        version = self.get_version() if ver is None else ver
        return (
            self.get_documents_dir()
            / str(self.doc_id)
            / str(version[0])
            / str(version[1])
        )

    def get_refs_dir(self, ver: Version | None = None) -> Path:
        version = self.get_version() if ver is None else ver
        return (
            cache_folder_path
            / "refs"
            / str(self.doc_id)
            / str(version[0])
            / str(version[1])
        )

    def get_reflist_filename(self, ver: Version | None = None) -> Path:
        return self.get_refs_dir(ver) / "reflist_to"

    def getlogfilename(self) -> Path:
        return self.get_doc_dir() / "changelog"

    def __write_changelog(
        self, ver: Version, operation: str, par_id: str, op_params: dict | None = None
    ):
        logname = self.getlogfilename()
        src = logname.open("r") if logname.exists() else None
        # Made in the same folder, so that it can replace the old changelog.
        # Writing over the old one would make XFS write it to the disk each time.
        destfd, tmpname = mkstemp(prefix="changelog.", dir=self.get_doc_dir())
        dest = os.fdopen(destfd, "w")

        # Always UTC, because ChangelogEntry reads the naive timestamp as UTC.
        timestamp = datetime.now(timezone.utc).strftime("%Y-%m-%d %H:%M:%S.%f")
        entry = {
            "group_id": self.modifier_group_id,
            "par_id": par_id,
            "op": operation,
            "op_params": op_params,
            "ver": ver,
            "time": timestamp,
        }
        dest.write(json.dumps(entry))
        dest.write("\n")

        while src:
            line = src.readline()
            if line:
                dest.write(line)
            else:
                src.close()
                src = None

        dest.close()
        os.chmod(tmpname, 0o664)
        os.replace(tmpname, logname)

    def __increment_version(
        self, op: str, par_id: str, increment_major: bool, op_params: dict | None = None
    ) -> Version:
        ver_exists = True
        ver = self.get_version()
        old_ver = None
        while ver_exists:
            old_ver = ver
            ver = (
                (old_ver[0] + 1, 0) if increment_major else (old_ver[0], old_ver[1] + 1)
            )
            ver_exists = (self.get_version_path(ver)).is_file()
        if increment_major:
            (self.get_documents_dir() / str(self.doc_id) / str(ver[0])).mkdir()
        if old_ver[0] > 0:
            shutil.copyfile(self.get_version_path(old_ver), self.get_version_path(ver))
        else:
            with self.get_version_path(ver).open("w"):
                pass
        self.__write_changelog(ver, op, par_id, op_params)
        self.version = ver
        self.par_cache = None
        self.par_map = None
        self.par_ids = None
        self.par_hashes = None
        self.source_doc = None
        self.settings_cache = {}
        self.own_settings = None
        self.single_par_cache = {}
        self.ref_doc_cache = {}
        return ver

    def __update_metadata(
        self, pars: list[DocParagraph], old_ver: Version, new_ver: Version
    ):
        if old_ver == new_ver:
            raise TimDbException("__update_metadata called with old_ver == new_ver")
        new_reflist_file = self.get_reflist_filename(new_ver)
        reflist = self.get_referenced_document_ids(old_ver)
        for p in pars:
            if p.is_reference():
                try:
                    referenced_pars = p.get_referenced_pars(blind_settings=False)
                except TimDbException:
                    pass
                else:
                    for par in referenced_pars:
                        try:
                            reflist.add(int(par.get_doc_id()))
                        except (ValueError, TypeError):
                            pass
        self.__save_reflist(new_reflist_file, reflist)

    def raise_if_not_exist(self, par_id: str):
        if not self.has_paragraph(par_id):
            self.raise_not_found(par_id)

    def raise_not_found(self, par_id: str) -> NoReturn:
        raise TimDbException(self.get_par_not_found_msg(par_id))

    def get_par_not_found_msg(self, par_id: str):
        return f"Document {self.doc_id}: Paragraph not found: {par_id}"

    def has_paragraph(self, par_id: str) -> bool:
        """Checks if the document has the given paragraph.

        :param par_id: The paragraph id.
        :return: Boolean.

        """
        self.ensure_par_ids_loaded()
        return par_id in self.par_ids

    def get_paragraph(self, par_id: str) -> DocParagraph:
        if self.preload_option == PreloadOption.all:
            self.ensure_pars_loaded()
            try:
                return self.par_map[par_id]["c"]
            except KeyError:
                return self.raise_not_found(par_id)
        cached = self.single_par_cache.get(par_id)
        if cached:
            return cached
        self.ensure_par_ids_loaded()
        try:
            idx = self.par_ids.index(par_id)
        except ValueError:
            return self.raise_not_found(par_id)
        fetched = DocParagraph.get(self, self.par_ids[idx], self.par_hashes[idx])
        self.single_par_cache[par_id] = fetched
        return fetched

    def add_text(self, text: str) -> list[DocParagraph]:
        """Converts the given text to (possibly) multiple paragraphs and adds them to the document."""
        pars, _ = self.text_to_paragraphs(text, False)
        old_ver = self.get_version()
        result = [self.add_paragraph_obj(p, update_meta=False) for p in pars]
        new_ver = self.get_version()
        self.__update_metadata(result, old_ver, new_ver)
        return result

    def add_paragraph_obj(self, p: DocParagraph, update_meta=True) -> DocParagraph:
        """Appends a new paragraph into the document.

        :param update_meta: Whether to update metadata.
        :param p: Paragraph to be added.
        :return: The same paragraph object

        """
        assert p.doc.doc_id == self.doc_id
        lines = self.get_doc_lines(self.get_version())
        self.ensure_free_par_id(lines, p)
        p.store()
        p.set_latest()
        old_ver = self.get_version()
        # The file of the new version has already the lines of the old one.
        new_ver = self.__increment_version(
            "Added",
            p.get_id(),
            increment_major=True,
            op_params={"hash": p.get_hash()},
        )
        with self.get_version_path(new_ver).open("a") as f:
            f.write(get_p_as_docline(p))
        if update_meta:
            self.__update_metadata([p], old_ver, new_ver)
        return p

    def add_paragraph(
        self, text: str, par_id: str | None = None, attrs: dict | None = None
    ) -> DocParagraph:
        """Appends a new paragraph into the document.

        :param par_id: The id of the paragraph or None if it should be autogenerated.
        :param attrs: The attributes for the paragraph.
        :param text: New paragraph text.
        :return: The new paragraph object.

        """
        p = DocParagraph.create(doc=self, par_id=par_id, md=text, attrs=attrs)
        return self.add_paragraph_obj(p)

    def delete_paragraph(self, par_id: str, par_index: int = -1) -> bool:
        """Removes a paragraph from the document.

        :param par_id: Paragraph id to remove.
        :param par_index: The index of the paragraph to remove, or -1 if not known.
        :return: Whether a paragraph was removed.
        """
        self.raise_if_not_exist(par_id)
        old_ver = self.get_version()
        index = 0
        result = False
        par_hash = None

        lines = self.get_doc_lines(old_ver)
        while index < len(lines):
            line = lines[index]
            if (  # remove only the first occurrence of the par_id
                # if there are multiple with the same id,
                # or the one with the given index if par_index is specified
                (not result)
                and line.startswith(par_id)
                and (par_index == -1 or index == par_index)
            ):
                result = True
                par_hash = line.rstrip("\n").partition("/")[2]
                lines[index] = ""  # remove the line by setting it to empty string
                break
            else:
                index += 1

        new_ver = self.__increment_version(
            "Deleted",
            par_id,
            increment_major=True,
            op_params={"hash": par_hash} if par_hash else None,
        )
        self.__update_metadata([], old_ver, new_ver)

        """
        # with self.get_version_path(old_ver).open("r") as f_src:
        #    with self.get_version_path(new_ver).open("w") as f:
                while True:
                    line = f_src.readline()
                    if not line:
                        return result
                    if (  # remove only the first occurrence of the par_id
                        # if there are multiple with the same id,
                        # or the one with the given index if par_index is specified
                        (not result)
                        and line.startswith(par_id)
                        and (par_index == -1 or index == par_index)
                    ):
                        result = True
                        pass
                    else:
                        f.write(line)
                    index += 1
        """
        with self.get_version_path(new_ver).open("w") as f:
            f.write("".join(lines))
        return result

    def insert_paragraph(
        self,
        text: str,
        insert_before_id: str | None = None,
        insert_after_id: str | None = None,
        attrs: dict | None = None,
        par_id: str | None = None,
    ) -> DocParagraph:
        """Inserts a paragraph before a given paragraph id.

        :param par_id: The id of the new paragraph or None if it should be autogenerated.
        :param attrs: The attributes for the paragraph.
        :param text: New paragraph text.
        :param insert_before_id: ID of the paragraph to insert before, or None if last.
        :param insert_after_id: ID of the paragraph to insert after, or None if first.
        :return: The inserted paragraph object.

        """
        p = DocParagraph.create(doc=self, par_id=par_id, md=text, attrs=attrs)
        return self.insert_paragraph_obj(
            p, insert_before_id=insert_before_id, insert_after_id=insert_after_id
        )

    def insert_setting_paragraph_obj(
        self,
        p: DocParagraph,
        insert_before_id: str | None = None,
    ):
        first_par = None
        # There may be preamble pars in the loaded par_ids list,
        # so we need to load the original par list to find the first par in the original document
        # TODO: It may be better to load paragraphs in an iterator and filter out preamble pars
        par_ids, _ = self._get_par_ids_impl()
        if par_ids:
            first_par = self.get_paragraph(par_ids[0])
        last_settings_par = None
        settings_pars = list(self.get_settings_pars())
        if settings_pars:
            last_settings_par = settings_pars[-1]
        if first_par is None:
            return self.add_paragraph_obj(p)
        for par in settings_pars:
            if par.id == insert_before_id:
                return self.insert_paragraph_obj(p, insert_before_id)
        if last_settings_par:
            return self.insert_paragraph_obj(p, insert_after_id=last_settings_par.id)
        else:
            return self.insert_paragraph_obj(p, insert_before_id=first_par.id)

    def insert_paragraph_obj(
        self,
        p: DocParagraph,
        insert_before_id: str | None = None,
        insert_after_id: str | None = None,
    ) -> DocParagraph:
        if not insert_before_id and not insert_after_id:
            return self.add_paragraph_obj(p)

        if "HELP_PAR" in (insert_after_id, insert_before_id):
            return self.add_paragraph_obj(p)

        old_ver = self.get_version()
        lines = self.get_doc_lines(old_ver)
        self.ensure_free_par_id(lines, p)

        p.store()
        p.set_latest()
        new_ver = self.__increment_version(
            "Inserted",
            p.get_id(),
            increment_major=True,
            op_params={
                **(
                    {"before_id": insert_before_id}
                    if insert_before_id
                    else {"after_id": insert_after_id}
                ),
                "hash": p.get_hash(),
            },
        )

        new_line = get_p_as_docline(p)
        for i in range(len(lines)):
            line = lines[i]
            if insert_before_id and line.startswith(insert_before_id):
                lines[i] = new_line + line
                break
            if insert_after_id and line.startswith(insert_after_id):
                lines[i] += new_line
                break

        with self.get_version_path(new_ver).open("w") as f:
            f.write("".join(lines))

        """ 
        # with old_path.open("r") as f_src, self.get_version_path(new_ver).open("w") as f:
            while True:
                line = f_src.readline()
                if not line:
                    break

                if insert_before_id and line.startswith(insert_before_id):
                    f.write(new_line)
                f.write(line)
                if insert_after_id and line.startswith(insert_after_id):
                    f.write(new_line)
        """
        self.__update_metadata([p], old_ver, new_ver)
        return p

    def get_unsaved_par_ids(self, version: Version) -> list[str]:
        """
        Find the paragraphs whose text in a version is not saved.

        A copy of a TIM may have only the newest text of each paragraph.

        :param version: The version.
        :return: The ids of the paragraphs.
        """
        pars = [line.rstrip("\n").split("/") for line in self.get_doc_lines(version)]
        return [
            par_id
            for par_id, *par_hash in pars
            if par_id
            and not (par_hash and DocParagraph.is_stored(self, par_id, par_hash[0]))
        ]

    def restore_version(self, version: Version) -> DocumentEditResult:
        """
        Return the whole document to an earlier version.

        This makes one new version, so it can be undone by returning to the version
        before it.

        :param version: The version to return to.
        :return: The changed paragraphs. Empty if the document was already the same.
        :raises TimDbException: If the version does not exist or some of its text is
            not saved.
        """
        old_ver = self.get_version()
        if not self.version_exists(self.doc_id, version):
            raise TimDbException("This document version does not exist.")
        if self.get_unsaved_par_ids(version):
            raise TimDbException("The old text of some paragraphs is not saved.")
        result = DocumentEditResult()
        lines, old_lines = self.get_doc_lines(version), self.get_doc_lines(old_ver)
        if lines == old_lines:
            return result

        def read_pars(doc_lines: list[str]) -> dict[str, DocParagraph]:
            """
            Read the paragraphs of a version.

            :param doc_lines: The lines of the version.
            :return: The paragraphs by id.
            """
            pairs = [line.rstrip("\n").split("/") for line in doc_lines if "/" in line]
            return {i: DocParagraph.get(self, i, h) for i, h, *_ in pairs}

        old_pars, pars = read_pars(old_lines), read_pars(lines)
        for par_id, p in pars.items():
            old = old_pars.get(par_id)
            if old is None:
                result.added.append(p)
            elif old.get_hash() != p.get_hash():
                result.changed.append(p)
            p.set_latest()
        result.deleted = [p for i, p in old_pars.items() if i not in pars]
        new_ver = self.__increment_version(
            OperationType.Restore.value,
            "",
            increment_major=True,
            op_params={"ver": version},
        )
        with self.get_version_path(new_ver).open("w") as f:
            f.write("".join(lines))
        return result

    def ensure_free_par_id(self, lines, p: DocParagraph):
        """
        Ensures that the paragraph id of the given paragraph
         is not already used in the document version.
        :param lines: The lines of the document version to
                      check for existing paragraph ids.
        :param p: paragraph whose id should be checked and changed if necessary.
        :return: free par_id
        """
        while True:
            par_id = p.get_id()
            idx = find_par_id_from_doc_lines(lines, par_id)
            if idx == -1:
                return par_id
            new_par_id = random_id()
            msg = (
                f"Paragraph with id {par_id} already exists in document {self.doc_id}. "
                f" - changing to {new_par_id}"
            )
            log_error(msg)
            add_g_error(msg)
            p.set_id(new_par_id)

    def get_doc_lines(self, ver: Version) -> list[str]:
        """
        Gets the lines of the document version as a list of strings.
        :param ver: The version to get the lines from.
        :return: List of lines in the document version
                 or empty list if the version does not exist.
        """
        try:
            with self.get_version_path(ver).open("r") as f:
                return f.readlines()
        except FileNotFoundError:
            return []

    def modify_paragraph(
        self, par_id: str, new_text: str, new_attrs: dict | None = None
    ) -> DocParagraph:
        """Modifies the text of the given paragraph.

        :param par_id: Paragraph id.
        :param new_text: New text.
        :param new_attrs: New attributes.
        :return: The new paragraph object.

        """

        if new_attrs is None:
            new_attrs = self.get_paragraph(par_id).get_attrs()

        p = DocParagraph.create(md=new_text, doc=self, par_id=par_id, attrs=new_attrs)
        return self.modify_paragraph_obj(par_id, p)

    def modify_paragraph_obj(
        self, par_id: str, p: DocParagraph, force=False
    ) -> DocParagraph:
        if not self.has_paragraph(par_id):
            raise KeyError(
                f"No paragraph {par_id} in document {self.doc_id} version {self.get_version()}"
            )

        p_src: DocParagraph | None = None
        if not force:
            p_src = DocParagraph.get_latest(self, par_id)
        p.set_id(par_id)
        new_hash = p.get_hash()
        p.store()
        p.set_latest()
        old_ver = self.get_version()
        old_hash = ""
        if p_src:
            old_hash = p_src.get_hash()
            if p.is_same_as(p_src):
                return p
        new_ver = self.__increment_version(
            "Modified",
            par_id,
            increment_major=False,
            op_params={"old_hash": old_hash, "new_hash": new_hash},
        )

        old_line_start = par_id
        new_line = get_p_as_docline(p)

        # This is not the most efficient way to modify a single line,
        """  
        # with self.get_version_path(old_ver).open("r") as f_src, self.get_version_path(
            new_ver
        ).open("w") as f:
            while True:
                line = f_src.readline()
                if not line:
                    break
                if line.startswith(old_line_start) or line == old_line_legacy:
                    f.write(new_line)
                else:
                    f.write(line)
        """
        lines = self.get_doc_lines(old_ver)

        for i in range(len(lines)):
            line = lines[i]
            if line.startswith(old_line_start):
                lines[i] = new_line
                break

        with self.get_version_path(new_ver).open("w") as f:
            f.write("".join(lines))

        self.__update_metadata([p], old_ver, new_ver)
        return p

    def parwise_diff(self, other_doc: Document, view_ctx: ViewContext | None = None):
        if self.get_version() == other_doc.get_version():
            return
        old_pars = self.get_paragraphs()
        old_ids = [par.get_id() for par in old_pars]
        new_pars = other_doc.get_paragraphs()
        new_ids = [par.get_id() for par in new_pars]
        s = SequenceMatcher(None, old_ids, new_ids)
        opcodes = s.get_opcodes()
        if view_ctx:
            DocParagraph.preload_htmls(
                old_pars, self.get_settings(), view_ctx, persist=False
            )
            DocParagraph.preload_htmls(
                new_pars, other_doc.get_settings(), view_ctx, persist=False
            )
        for tag, i1, i2, j1, j2 in opcodes:
            if tag == "insert":
                yield {
                    "type": tag,
                    "after_id": old_ids[i2 - 1] if i2 > 0 else None,
                    "content": new_pars[j1:j2],
                }
            if tag == "replace":
                yield {
                    "type": tag,
                    "start_id": old_ids[i1],
                    "end_id": old_ids[i2] if i2 < len(old_ids) else None,
                    "content": new_pars[j1:j2],
                }
            if tag == "delete":
                yield {
                    "type": tag,
                    "start_id": old_ids[i1],
                    "end_id": old_ids[i2] if i2 < len(old_ids) else None,
                }
            if tag == "equal":
                for old, new in zip(old_pars[i1:i2], new_pars[j1:j2]):
                    if not old.is_same_as(new):
                        yield {"type": "change", "id": old.get_id(), "content": [new]}
                    # Skip references because they have not been dereferenced and no HTML is available.
                    elif (
                        view_ctx
                        and not old.is_reference()
                        and not old.is_same_as_html(new, view_ctx)
                    ):
                        yield {"type": "change", "id": old.get_id(), "content": [new]}

    def update_section(
        self,
        new_pars: list[DocParagraph],
        par_id_first: str,
        par_id_last: str,
        do_validation: DoValidation = DoValidation.EXCEPTION,
    ) -> tuple[str, str, DocumentEditResult]:
        """Updates a section of the document.

        :param new_pars: pars to replace the section with.
        :param par_id_first: The id of the paragraph that denotes the start of the section.
        :param par_id_last: The id of the paragraph that denotes the end of the section.
        :param do_validation: throws ValidationException if EXCEPTION and validation issues are found.
        :return: A tuple of (new_text, old_text, edit_result).
        """

        from timApp.document.renameids import abort_if_duplicate_ids

        # check_and_rename_attribute("area", new_pars, self, area_renamed)
        # new_par_id_set = {par.get_id() for par in new_pars}
        all_pars = [par for par in self]
        all_par_ids = [par.get_id() for par in all_pars]
        start_index = all_par_ids.index(par_id_first)
        if par_id_last == MISSING_AREA_END_PAR_ID:
            par_id_last = all_par_ids[-1]
        end_index = all_par_ids.index(par_id_last)
        old_pars = all_pars[start_index : end_index + 1]
        other_par_ids = all_par_ids[:]
        del other_par_ids[start_index : end_index + 1]
        changes = abort_if_duplicate_ids(
            self,
            new_pars,
            auto_rename_ids=True,
            no_other_checks=False,
            existing_ids=set(other_par_ids),
        )
        """ 
        intersection = new_par_id_set & set(other_par_ids)
        if intersection:
            raise TimDbException("Duplicate id(s): " + str(intersection))
        """
        id1, id2, edit_result = self._perform_update(
            new_pars,
            old_pars,
            last_par_id=(
                all_par_ids[end_index + 1] if end_index + 1 < len(all_par_ids) else None
            ),
            start_index=start_index,
        )
        if changes:
            edit_result.warnings = list_to_html(changes)
        return id1, id2, edit_result

    def _perform_update(
        self,
        new_pars: list[DocParagraph],
        old_pars: list[DocParagraph],
        last_par_id=None,
        start_index=0,
    ) -> tuple[str, str, DocumentEditResult] | tuple[None, None, DocumentEditResult]:
        """
        This is very unoptimized implementation that performs the update
        by doing individual insert, delete and modify operations
        for each paragraph.
        :param new_pars: list of editor pars
        :param old_pars: list of original pars in the document in the same section
        :param last_par_id: documents lats block par id
        :param start_index: the index of the first par in the section to update,
               used for correct deletion when duplicate ids are present
        :return:
        """
        old_ids = [par.get_id() for par in old_pars]
        new_ids = [par.get_id() for par in new_pars]
        s = SequenceMatcher(None, old_ids, new_ids)
        opcodes = s.get_opcodes()
        result = DocumentEditResult()
        # Do delete operations first to avoid duplicate ids
        del_count = 0
        for tag, i1, i2, j1, j2 in [
            opcode for opcode in opcodes if opcode[0] in ["delete", "replace"]
        ]:
            for idx in range(i1, i2):
                par = old_pars[idx]
                par_id = old_ids[idx]
                # Force to check par in given index because there is duplicate ids
                # in the document, and we want to delete only the correct one
                if self.delete_paragraph(par_id, start_index + idx - del_count):
                    del_count += 1
                    result.deleted.append(par)
        for tag, i1, i2, j1, j2 in opcodes:
            if tag == "replace":
                for par in new_pars[j1:j2]:
                    before_i = self.find_insert_index(i2, old_ids)
                    inserted = self.insert_paragraph(
                        par.get_markdown(),
                        attrs=par.get_attrs(),
                        par_id=par.get_id(),
                        insert_before_id=(
                            old_ids[before_i]
                            if before_i < len(old_ids)
                            else last_par_id
                        ),
                    )
                    result.added.append(inserted)
            elif tag == "insert":
                for par in new_pars[j1:j2]:
                    before_i = self.find_insert_index(i2, old_ids)
                    inserted = self.insert_paragraph(
                        par.get_markdown(),
                        attrs=par.get_attrs(),
                        par_id=par.get_id(),
                        insert_before_id=(
                            old_ids[before_i]
                            if before_i < len(old_ids)
                            else last_par_id
                        ),
                    )
                    result.added.append(inserted)
            elif tag == "equal":
                for idx, (new_par, old_par) in enumerate(
                    zip(new_pars[j1:j2], old_pars[i1:i2])
                ):
                    if (
                        new_par.get_hash() != old_par.get_hash()
                        or new_par.get_attrs() != old_par.get_attrs()
                    ):
                        if self.has_paragraph(old_par.get_id()):
                            self.modify_paragraph(
                                old_par.get_id(),
                                new_par.get_markdown(),
                                new_attrs=new_par.get_attrs(),
                            )
                            result.changed.append(old_par)
                        else:
                            before_i = self.find_insert_index(j1 + idx, new_ids)
                            inserted = self.insert_paragraph(
                                new_par.get_markdown(),
                                attrs=new_par.get_attrs(),
                                par_id=new_par.get_id(),
                                insert_before_id=(
                                    old_ids[before_i]
                                    if before_i < len(old_ids)
                                    else last_par_id
                                ),
                            )
                            result.added.append(inserted)
        if not new_ids:
            return None, None, result
        return new_ids[0], new_ids[-1], result

    def pars_for_update(
        self,
        text: str,
        original: str,
        strict_validation: bool = True,
        regenerate_ids: bool = False,
    ) -> tuple[list[DocParagraph], list[DocParagraph]]:
        """
        Parse the paragraphs that update compares.

        :param text: The new text for the document.
        :param original: The original text for the document.
        :param strict_validation: Whether to use stricter validation rules for areas etc.
        :param regenerate_ids: If True, paragraph IDs are regenerated for all blocks.
        :return: The new and the original paragraphs. Duplicate ids of the new ones
            are renamed.
        :raises ValidationException: If the new text has errors.
        """
        dp = DocumentParser(text)
        dp.add_missing_attributes(force_new_ids=regenerate_ids)
        vr = dp.validate_structure()
        if strict_validation:
            vr.raise_if_has_any_issues()
        else:
            vr.raise_if_has_critical_issues()
        new_pars = dp.get_blocks()

        # If the original document has validation errors, it probably means the document export routine has a bug.
        dp_orig = DocumentParser(original)
        dp_orig.add_missing_attributes()

        new_pars = DocParagraph.from_dicts(self, new_pars)

        from timApp.document.renameids import abort_if_duplicate_ids

        empty_doc = Document(-1)  # Empty document for id checking
        abort_if_duplicate_ids(
            empty_doc, new_pars, auto_rename_ids=True, no_other_checks=False
        )
        """
        vr = dp_orig.validate_structure()
        try:
            # TODO: think is there is sense stopping the save
            # TODO: perhaps log the error instead of raising
            vr.raise_if_has_critical_issues()
        except ValidationException as e:
            raise ValidationException(
                "The original document contained a syntax error. "
                "This is probably a TIM bug; please report it. "
                f"Additional information: {e}"
            )
        """
        blocks = dp_orig.get_blocks()
        """
        new_ids = {p["id"] for p in new_pars} - {p["id"] for p in blocks}
        conflicting_ids = new_ids & set(self.get_par_ids())
        if conflicting_ids:
            raise ValidationException(get_duplicate_id_msg(conflicting_ids))
        """
        old_pars = DocParagraph.from_dicts(self, blocks)
        return new_pars, old_pars

    def update(
        self, text: str, original: str, strict_validation=True, regenerate_ids=False
    ) -> tuple[str, str, DocumentEditResult]:
        """Replaces the document's contents with the specified text.

        :param text: The new text for the document.
        :param original: The original text for the document.
        :param strict_validation: Whether to use stricter validation rules for areas etc.
        :param regenerate_ids: If True, paragraph IDs are regenerated for all blocks.

        """
        new_pars, old_pars = self.pars_for_update(
            text, original, strict_validation, regenerate_ids
        )
        return self._perform_update(new_pars, old_pars, start_index=0)

    def find_insert_index(self, i2, old_ids):
        before_i = i2
        while before_i < len(old_ids) and not self.has_paragraph(old_ids[before_i]):
            before_i += 1
        return before_i

    def get_index(self, view_ctx: ViewContext) -> list[tuple]:
        pars = [par for par in get_par_iterator(self)]
        DocParagraph.preload_htmls(pars, self.get_settings(), view_ctx)
        pars = dereference_pars(pars, context_doc=self, view_ctx=view_ctx)

        # Skip plugins
        html_list = [
            par.get_html(view_ctx, no_persist=False)
            for par in pars
            if not par.is_dynamic()
        ]
        return get_index_from_html_list(html_list)

    def get_changelog_of_saves(self, max_saves: int) -> tuple[Changelog, bool]:
        """
        Get the newest changes so that there are at most the given number of saves.

        The saves that were undone by returning to a version are not counted, so the
        version that was returned is not left out even if a lot was undone.

        :param max_saves: The maximum number of saves.
        :return: The changes and whether there are older ones.
        """
        log = Changelog()
        logname = self.getlogfilename()
        if not logname.is_file():
            return log, False
        with logname.open("r") as f:
            for line in f:
                self.append_to_log(line, log)
                if log.num_saves > max_saves:
                    log.entries.pop()
                    return log, True
                if len(log.entries) >= max_saves * MAX_CHANGES_PER_SAVE:
                    return log, bool(f.readline())
        return log, False

    def get_changelog(
        self, max_entries: int = 100, complete_history: bool = False
    ) -> Changelog:
        log = Changelog()
        logname = self.getlogfilename()
        if not logname.is_file():
            return Changelog()

        with logname.open("r") as f:
            lc = max_entries
            while lc != 0 or complete_history:
                line = f.readline()
                if not line:
                    break
                self.append_to_log(line, log)
                lc -= 1
        return log

    def append_to_log(self, line: str, log: Changelog) -> None:
        try:
            entry = json.loads(line)
            log.append(ChangelogEntry(**entry))
        except ValueError:
            print(f"doc id {self.doc_id}: malformed log line: {line}")

    def delete_section(self, area_start, area_end) -> DocumentEditResult:
        result = DocumentEditResult()
        for par in self.get_section(area_start, area_end):
            if self.delete_paragraph(par.get_id()):
                result.deleted.append(par)
        return result

    def get_paragraph_by_task_id(self, task_id: str) -> DocParagraph or None:
        # TODO: optimize with par_ids and par_hashes
        with self.__iter__() as i:
            for par in i:
                if par.get_attr("taskId") == task_id:
                    return par
        return None

    def get_named_section(self, section_name: str) -> list[DocParagraph]:
        if self.preload_option == PreloadOption.all:
            self.ensure_pars_loaded()
        get_all = section_name == AREA_NAME_FOR_WHOLE_DOCUMENT
        start_found = False
        end_found = False
        pars = []
        all_start = -1
        with self.__iter__() as i:
            for par in i:
                area = par.get_attr("area")
                if area == section_name or get_all:
                    if area == AREA_NAME_FOR_WHOLE_DOCUMENT and get_all:
                        # If document has name ALL, start here
                        pars = []
                        all_start = 0
                    start_found = True
                if start_found and not (par.is_settings() and get_all):
                    pars.append(par)
                if par.get_attr("area_end") == section_name:
                    end_found = True
                    break

        if (all_start >= 0) and get_all:
            # If document has name ALL, do not include ALL par itself
            return pars[all_start + 1 :]

        if get_all:
            end_found = True
        if not start_found or not end_found:
            raise InvalidReferenceException("Area not found: " + section_name)
        return pars

    def named_section_exists(self, section_name: str) -> bool:
        with self.__iter__() as i:
            for par in i:
                if par.get_attr("area") == section_name:
                    return True
        return False

    def calculate_referenced_document_ids(self, ver: Version | None = None) -> set[int]:
        """Gets all the document ids that are referenced from this document recursively.

        :return: The set of the document ids.

        """

        refs = set()
        source = self
        if ver is not None:
            from timApp.document.documentversion import DocumentVersion

            source = DocumentVersion(self.doc_id, ver)
            source.docinfo = self.docinfo

        for p in source:
            if p.is_reference():
                try:
                    referenced_pars = p.get_referenced_pars(blind_settings=False)
                except TimDbException:
                    pass
                else:
                    for par in referenced_pars:
                        try:
                            refs.add(int(par.get_doc_id()))
                        except (ValueError, TypeError):
                            pass
        return refs

    @staticmethod
    def __load_reflist(reflist_name: Path) -> set[int]:
        with reflist_name.open("r") as reffile:
            return set(json.loads(reffile.read()))

    @staticmethod
    def __save_reflist(reflist_name: Path, reflist: set[int]):
        f: Path = reflist_name.parent
        f.mkdir(exist_ok=True, parents=True)

        with reflist_name.open("w") as reffile:
            reffile.write(json.dumps(list(reflist)))

    def get_referenced_document_ids(self, ver: Version | None = None) -> set[int]:
        reflist_name = self.get_reflist_filename(ver)
        if reflist_name.is_file():
            reflist = self.__load_reflist(reflist_name)
        else:
            reflist = self.calculate_referenced_document_ids(ver)
            self.__save_reflist(reflist_name, reflist)
        return reflist

    def get_paragraphs(self, include_preamble=False) -> list[DocParagraph]:
        self.ensure_pars_loaded()
        if include_preamble and not self.preamble_included:
            # Make sure settings has been cached before preamble inclusion.
            # Otherwise, getting settings after preamble inclusion will not work properly.
            self.get_settings()

            self.insert_preamble_pars()
        return self.par_cache

    def get_dereferenced_paragraphs(self, view_ctx: ViewContext) -> list[DocParagraph]:
        return dereference_pars(
            self.get_paragraphs(), context_doc=self, view_ctx=view_ctx
        )

    def get_closest_paragraph_title(self, par_id: str | None):
        last_title = None
        with self.__iter__() as it:
            for par in it:
                title = par.get_title()
                if title is not None:
                    last_title = title
                if par.get_id() == par_id:
                    return last_title

        return None

    def get_latest_version(self):
        from timApp.document.documentversion import DocumentVersion

        return DocumentVersion(
            self.doc_id, self.get_version(), self.modifier_group_id, self.preload_option
        )

    def get_docinfo(self) -> DocInfo:
        if self.docinfo is None:
            from timApp.document.docentry import DocEntry

            self.docinfo = DocEntry.find_by_id(self.doc_id)
        return self.docinfo

    def get_source_document(self) -> Document | None:
        if self.source_doc is None:
            docinfo = self.get_docinfo()
            if docinfo.is_original_translation:
                # We can't call get_settings method here because of potential infinite recursion.
                # We therefore require that the source_document is always in the first settings paragraph of the
                # document. This should be true for citation docs.
                first_setting_par = next(self.get_settings_pars(), None)
                if not first_setting_par:
                    return None
                try:
                    settings = DocSettings.from_paragraph(first_setting_par)
                except TimDbException:
                    return None
                src_docid = settings.get_source_document()
                self.source_doc = (
                    Document(src_docid, preload_option=self.preload_option)
                    if src_docid is not None
                    else None
                )
            else:
                self.source_doc = docinfo.src_doc.document
                self.ref_doc_cache[str(self.source_doc.doc_id)] = self.source_doc
        return self.source_doc

    def get_last_par(self) -> DocParagraph | None:
        """Return the last block of the document.

        Without the blocks in memory, only the ids of the blocks are read
        from the version file and then the last block itself, not every
        block, which in a long document took seconds.

        :return: The last block, as iterating over the document gives it, or
            None if the document has no blocks.
        """
        if self.par_cache is not None:
            return self.par_cache[-1] if self.par_cache else None
        ids, hashes = self._get_par_ids_impl()
        if not ids:
            return None
        par_id, t = ids[-1], hashes[-1]
        if not t:
            # The line has just the id (_get_par_ids_impl gives None as its
            # hash); iterating uses the latest version then.
            return DocParagraph.get_latest(self, par_id)
        cached = self.single_par_cache.get(par_id)
        if cached:
            return cached
        fetched = DocParagraph.get(self, par_id, t)
        self.single_par_cache[par_id] = fetched
        return fetched

    def get_par_ids(self, no_preamble=False) -> list[str]:
        self.ensure_par_ids_loaded()
        if self.preamble_included and no_preamble:
            return self.par_ids[len(self.preamble_pars) :]
        else:
            return self.par_ids

    def ensure_par_ids_loaded(self) -> None:
        if self.par_ids is None or self.is_incomplete_cache:
            self._load_par_ids()

    def _load_par_ids(self):
        ids, hashes = self._get_par_ids_impl()
        self.par_ids = ids
        self.par_hashes = hashes

    def _get_par_ids_impl(self) -> tuple[list[str], list[str]]:
        par_ids = []
        par_hashes = []
        if not self.get_version_path().exists():
            return [], []
        with self.get_version_path().open("r", encoding="UTF-8") as f:
            while True:
                line = f.readline()
                if not line:
                    break
                if len(line) < 10:
                    # If a line does not have a parId, it is invalid.
                    # parId is at least 12 chars.
                    # Manually editing the file may introduce an empty line.
                    continue
                if len(line) > 14:
                    # Line contains both par_id and t
                    par_id, t, *_ = line.rstrip("\n").split("/", 2)
                else:
                    par_id, t = line.replace("\n", ""), None
                par_ids.append(par_id)
                par_hashes.append(t)
        return par_ids, par_hashes

    def insert_preamble_pars(self, class_names: list[str] | None = None):
        """
        Add preamble pars.
        :param class_names: Optionally include only pars any of the listed classes.
        :return: Preamble pars.
        """
        if self.preamble_included:
            return self.preamble_pars
        self.ensure_pars_loaded()

        # We must clone the preamble pars because they may be used in the context of multiple documents.
        # See the test test_preamble_ref.
        if not class_names:
            pars = [p.clone() for p in self.get_docinfo().get_preamble_pars()]
        else:
            # Get pars with any of the filter class names.
            pars = [
                p.clone()
                for p in self.get_docinfo().get_preamble_pars_with_class(class_names)
            ]
        current_ids = set(self.par_ids)
        preamble_ids = {p.get_id() for p in pars}
        if len(pars) != len(preamble_ids):
            raise PreambleException(
                "The paragraphs in preamble documents must have distinct ids among themselves."
            )
        isect = current_ids & preamble_ids
        if isect:
            raise PreambleException(
                "The paragraphs in the main document must "
                f"have distinct ids from the preamble documents. Conflicting ids: {isect}"
            )
        for p in pars:
            p.preamble_doc = p.doc.get_docinfo()
            p.doc = self
        self.preamble_pars = pars
        self.par_cache = pars + self.par_cache
        self.__update_par_map()
        self.preamble_included = True
        return pars

    def insert_temporary_pars(self, pars, context_par):
        if self.preload_option == PreloadOption.all:
            self.ensure_pars_loaded()
            if context_par is None:
                self.par_cache = pars + self.par_cache
            else:
                i = 0
                for i, par in enumerate(self.par_cache):
                    if par.get_id() == context_par.get_id():
                        break
                self.par_cache = (
                    self.par_cache[: i + 1] + pars + self.par_cache[i + 1 :]
                )
        else:
            if context_par is None:
                self.par_cache = pars
            else:
                self.par_cache = [context_par] + pars
            self.is_incomplete_cache = True
        self.__update_par_map()

    def replace_temporary_pars(
        self, pars: list[DocParagraph], context_par: DocParagraph | None
    ) -> None:
        """Replaces existing paragraphs with matching IDs in par_cache for previewing,
        and inserts any new paragraphs after context_par.

        :param pars: List of temporary paragraphs to apply.
        :param context_par: The paragraph after which new paragraphs should be inserted.
        """
        self.settings_cache = None
        self.own_settings = None
        self.ensure_pars_loaded()
        temp_map = {p.get_id(): p for p in pars if p.get_id()}
        new_cache = []
        seen_ids = set()
        for par in self.par_cache or []:
            pid = par.get_id()
            if pid in temp_map:
                new_cache.append(temp_map[pid])
                seen_ids.add(pid)
            else:
                new_cache.append(par)

        remaining = [p for p in pars if p.get_id() not in seen_ids]
        if remaining:
            if context_par is None:
                new_cache = remaining + new_cache
            else:
                idx = next(
                    (
                        i
                        for i, p in enumerate(new_cache)
                        if p.get_id() == context_par.get_id()
                    ),
                    -1,
                )
                new_cache = new_cache[: idx + 1] + remaining + new_cache[idx + 1 :]

        self.par_cache = new_cache
        self.__update_par_map()

    def clear_mem_cache(self) -> None:
        self.par_cache = None
        self.par_map = None
        self.version = None
        self.par_ids = None
        self.par_hashes = None
        self.source_doc = None
        self.settings_cache = {}
        self.ref_doc_cache = {}
        self.single_par_cache = {}

    def get_ref_doc(
        self,
        ref_docid_str: str,
        preload_option: PreloadOption | None = None,
        resolve_preamble_refs: bool = False,
        path: str | None = None,
    ):
        cached = self.ref_doc_cache.get(ref_docid_str)
        preload_option = (
            preload_option if preload_option is not None else self.preload_option
        )
        if not cached:
            try:
                ref_docid = int(ref_docid_str)
            except ValueError:
                from timApp.document.docentry import DocEntry

                # A relative path is relative to the document that has the
                # reference. A referenced document, whose reference is
                # resolved through another one, has no DocInfo yet.
                docinfo = self.get_docinfo()
                ref_docid = DocEntry.find_id_by_path(
                    ref_docid_str,
                    docinfo.location if docinfo else path or "",
                )
                if ref_docid == 0:
                    raise InvalidReferenceException(
                        f'Invalid reference document: "{ref_docid_str}"'
                    )

            cached = Document(ref_docid, preload_option=preload_option)
            if not cached.exists():
                raise InvalidReferenceException(
                    "The referenced document does not exist."
                )
            # PERF: Enabling this is REALLY slow! It essentially causes all paragraph reference lookups be O(k*n)
            #       where k = number of preambles and n = number of paragraphs in the document.
            # Enabling this allows to reference paragraphs inserted via preamble documents.
            # This is currently disabled in UI, but it is used in a few documents
            # (e.g. a preamble has a plugin with macros and children override the macro, and user wants to
            #  reference the plugin with the overridden macros).
            if resolve_preamble_refs:
                cached.insert_preamble_pars()
            self.ref_doc_cache[ref_docid_str] = cached
        return cached

    def validate(self) -> ValidationResult:
        return DocumentParser(self.export_markdown()).validate_structure()

    def get_word_list(self) -> list[str]:
        set_of_words = set()
        for p in self:
            if p.is_reference() and not p.is_translation():
                continue
            md = p.get_markdown()
            parts = md.split()
            for part in parts:
                if part.isalnum():
                    set_of_words.add(part)
        return list(set_of_words)


def add_index_entry(index_table, current_headers, header):
    level = int(header.tag[1:])
    current = {"id": header.get("id"), "text": header.text_content(), "level": level}
    if level == 1:
        if current_headers is not None:
            index_table.append(current_headers)
        current_headers = (current, [])
    elif current_headers is not None:
        current_headers[1].append(current)
    return current_headers


class CacheIterator:
    def __init__(self, i):
        self.i = i

    def __enter__(self):
        return self

    def __exit__(self, exc_type, exc_val, exc_tb):
        pass

    def __iter__(self):
        return self.i

    def __next__(self) -> DocParagraph:
        return self.i.__next__()

    def close(self) -> None:
        """Do nothing: there is no open file, unlike in the other iterators."""


def get_par_iterator(
    doc: Document,
) -> DocParagraphIter | ParallelParagraphIter:
    if has_request_context():
        # Check if native_iter=true is set in the request.
        if request.args.get("native_iter", None):
            return ParallelParagraphIter(doc)
    return DocParagraphIter(doc)


@dataclass(slots=True)
class ParallelParagraphIter:
    doc: Document
    _iterator: Generator[DocParagraph, None, None] | None = None

    def __enter__(self):
        return self

    def __exit__(self, exc_type, exc_val, exc_tb):
        pass

    def __iter__(self):
        return self._do_iter()

    def __next__(self) -> DocParagraph:
        if not self._iterator:
            self._iterator = self._do_iter()
        return next(self._iterator)

    def _do_iter(self) -> Generator[DocParagraph, None, None]:
        from tim_rust.python import read_all_blocks

        cached_blocks = set(k for k in self.doc.single_par_cache)
        version_path = self.doc.get_version_path(self.doc.get_version()).as_posix()
        blocks = read_all_blocks(self.doc.doc_id, version_path, cached_blocks)
        for block_json in blocks:
            par_id = block_json["id"]
            if p := self.doc.single_par_cache.get(par_id):
                yield p
                continue

            p = DocParagraph.from_dict(self.doc, block_json)
            self.doc.single_par_cache[p.get_id()] = p
            yield p


class DocParagraphIter:
    def __init__(self, doc: Document):
        self.doc = doc
        self.next_index = 0
        name = doc.get_version_path(doc.get_version())
        self.f = name.open("r") if name.is_file() else None

    def __enter__(self):
        return self

    def __exit__(self, exc_type, exc_val, exc_tb):
        self.close()

    def __iter__(self):
        return self

    def __next__(self) -> DocParagraph:
        if not self.f:
            raise StopIteration
        while True:
            line = self.f.readline()
            if not line:
                self.close()
                raise StopIteration
            if len(line) < 10:
                log_error(f"Doc: {self.doc.doc_id} - bad line {line}")
                continue
            if line != "\n":
                if len(line) > 14:
                    # Line contains both par_id and t
                    par_id, t, *_ = line.rstrip("\n").split("/", 2)
                    cached = self.doc.single_par_cache.get(par_id)
                    if cached:
                        return cached
                    fetched = DocParagraph.get(self.doc, par_id, t)
                    self.doc.single_par_cache[par_id] = fetched
                    return fetched
                else:
                    # Line contains just par_id, use the latest t
                    return DocParagraph.get_latest(self.doc, line.rstrip("\n"))

    def close(self):
        if self.f:
            self.f.close()
            self.f = None


def get_index_from_html_list(html_table) -> list[tuple]:
    index = []
    current_headers = None
    for htmlstr in html_table:
        try:
            index_entry = html.fragment_fromstring(
                presanitize_html_body(htmlstr), create_parent=True
            )
        except etree.XMLSyntaxError:
            continue
        if index_entry.tag == "div":
            for header in index_entry.iter("h1", "h2", "h3"):
                current_headers = add_index_entry(index, current_headers, header)
        elif index_entry.tag.startswith("h"):
            current_headers = add_index_entry(index, current_headers, index_entry)
    if current_headers is not None:
        index.append(current_headers)
    return index


def dereference_pars(
    pars: Iterable[DocParagraph], context_doc: Document, view_ctx: ViewContext | None
) -> list[DocParagraph]:
    """Resolves references in the given paragraphs.

    :param view_ctx:
    :param pars: The DocParagraphs to be processed.
    :param context_doc: The document being processing.

    """
    new_pars = []
    src_doc = context_doc.get_source_document()
    for par in pars:
        if par.is_reference():
            try:
                new_pars += par.get_referenced_pars(view_ctx)
            except TimDbException as e:
                err_par = DocParagraph.create(
                    par.doc, par_id=par.get_id(), md="", html=get_error_html(e)
                )

                new_pars.append(err_par)
        else:
            # If all the following is true:
            #
            # * we are processing a translated document
            # * the document has a preamble that has at least one plugin
            # * the preamble does not have a translation
            # * the current paragraph has not already been dereferenced earlier
            #
            # then, in order to make the answers go under the plugin at the original document,
            # we have to "lie" that the paragraph has been dereferenced.
            # This case is tested in test_plugin_in_preamble.
            if src_doc is not None and par.original is None:
                p = par.from_preamble()
                if p and p.document.get_source_document() is None:
                    par.original = par
                    par.ref_doc = src_doc
            new_pars.append(par)
    return new_pars
