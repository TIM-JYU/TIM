import type {IController, IFormController, IHttpResponse} from "angular";
import * as iots from "io-ts";
import {timApp} from "tim/app";
import {
    isManageResponse,
    showRenameDialog,
} from "tim/document/editing/showRenameDialog";
import {showMessageDialog} from "tim/ui/showMessageDialog";
import {angularDialog} from "tim/ui/angulardialog/dialog.service";
import type {AngularDialogComponent} from "tim/ui/angulardialog/angular-dialog-component.directive";
import * as snv from "tim/ui/shortNameValidator";
import * as tem from "tim/ui/formErrorMessage";
import type {IChangelogEntry} from "tim/document/editing/IChangelogEntry";
import {
    updateTranslationData,
    updateTranslatorLanguages,
} from "tim/document/languages";
import type {IManageResponse} from "tim/document/editing/edittypes";
import {conflictVersions, lineOffsets} from "tim/editor/conflictnotes";
import type {IMergeTexts} from "tim/editor/lineorigin";
import type {
    IConflictApply,
    ILineRange,
} from "tim/editor/merge-review.component";
import type {IGroup} from "tim/user/IUser";
import {Users} from "tim/user/userService";
import {manageglobals} from "tim/util/globals";
import {$http, $injector, $rootScope, $timeout} from "tim/util/ngimport";
import {
    capitalizeFirstLetter,
    clone,
    markAsUsed,
    TimStorage,
    to,
    to2,
} from "tim/util/utils";
import type {
    IDocument,
    IFolder,
    IFullDocument,
    IItem,
    IEditableTranslation,
    ILanguage,
    ITranslator,
} from "tim/item/IItem";
import {redirectToItem, getItemTypeName} from "tim/item/IItem";
import {selectInTextArea} from "tim/item/textArea";
import "tim/item/historyBlock";

markAsUsed(snv, tem);

// The key under which the draggable merge panel keeps its place and size.
const MERGE_REVIEW_KEY = "manageMergeReview";
// How long typing must pause before the merge panel follows the text.
const TEXT_FOLLOW_MS = 500;

export interface IAlias {
    name: string;
    location: string;
    path: string;
    publicChanged: boolean;
    public: boolean;
}

/**
 * The changes of one save in the document history.
 */
interface IHistorySave {
    key: string;
    changes: IChangelogEntry[]; // the newest first
    previous?: IChangelogEntry; // the change before the save
    summary: string;
    undoneBy?: IHistorySave; // the return to an earlier version
    numUndone: number; // the number of the changes that this return has undone
}

/**
 * What was found from the history of the document.
 */
interface IHistorySearch {
    changes: Array<{
        change: IChangelogEntry;
        previous: [number, number] | null; // the version before the change
        // The found paragraphs that returning to a version has changed.
        paragraphs: Array<{par_id: string; op: string}>;
    }>;
    texts: Array<{
        par_id: string;
        excerpt: string; // the found text and some text around it
        added: IChangelogEntry;
        removed: IChangelogEntry | null; // null if the text is still there
        last_version: [number, number];
    }>;
    has_more: boolean;
    files: string[]; // the files of the found texts, only for administrators
    content?: boolean; // whether the contents were searched too, set by the browser
}

/**
 * Gets the name of the operation of a change. Some old changes have only updated
 * the stored data of a block, so there are no differences to see.
 * @param v The change.
 */
function getOperationName(v: IChangelogEntry): string {
    const isSame =
        v.op === "Modified" && v.op_params?.old_hash === v.op_params?.new_hash;
    return isSame ? "Modified (same text)" : v.op;
}

/**
 * Groups the changes by save.
 * @param versions The changes, the newest first.
 */
function groupBySave(versions: IChangelogEntry[]): IHistorySave[] {
    const saves: IHistorySave[] = [];
    let restore: IHistorySave | undefined;
    for (const v of versions) {
        let save = saves[saves.length - 1];
        if (save && v.same_save) {
            save.changes.push(v);
        } else {
            if (save) {
                save.previous = v;
            }
            save = {
                key: v.ver.join("."),
                changes: [v],
                summary: "",
                undoneBy: v.undone ? restore : undefined,
                numUndone: 0,
            };
            saves.push(save);
            if (v.op === "Restored" && !v.undone) {
                restore = save;
            }
        }
        if (save.undoneBy) {
            save.undoneBy.numUndone++;
        }
    }
    for (const save of saves) {
        const counts = new Map<string, number>();
        for (const c of save.changes) {
            const name = getOperationName(c);
            counts.set(name, (counts.get(name) ?? 0) + 1);
        }
        save.summary =
            save.changes.length === 1
                ? getOperationName(save.changes[0])
                : [...counts].map(([op, n]) => `${op} ${n}`).join(", ");
    }
    return saves;
}

export class PermCtrl implements IController {
    private wikiRoot: string;
    private newTitle: string;
    private newFolderName: string;
    private hasMoreChangelog?: boolean;
    private changelogLength = 100;
    private historyVersions?: IChangelogEntry[];
    private historySaves: IHistorySave[] = [];
    private openHistory = new Set<string>(); // the closed ones if all are open
    private allHistoryOpen = false;
    private historySearchText = "";
    private historySearchContent = false;
    private historySearchRegexp = false;
    private historySearchIgnoreCase = true;
    private historySearch?: IHistorySearch;
    private translations: IEditableTranslation[] = [];
    private sourceLanguages: ILanguage[] = [];
    private targetLanguages: ILanguage[] = [];
    private documentLanguages: ILanguage[] = [];
    private translators: ITranslator[] = [];
    private newTranslation: {
        language: string;
        title: string;
        translator: string;
    };
    private mayTranslate = false;
    private notManual = false;
    private translatorAvailable = true;
    private translationInProgress: boolean = false;
    private deleteButtonText = "";
    private errorMessage = "";
    private whyCannotTranslate = "";
    private availableTranslators: string[] = [];
    private accessTypes: Array<unknown>; // TODO proper type
    private orgs: IGroup[];
    private item: IFullDocument | IFolder;
    private newName?: string;
    private oldFolderName?: string;
    private oldName?: string;
    private fulltext?: string;
    // The error of the latest save, closed when saving again.
    private saveErrorDialog?: AngularDialogComponent<unknown, unknown>;
    // False also for an editor who can edit only own paragraphs: then the server
    // does not send the text and the history of the document.
    private readonly canEditAll: boolean;
    private errors?: string;
    private changelogLoading: boolean = false;
    private newAlias: {location: string};
    private copyParams: {copy: number};
    private citeParams: {cite: number};
    private aliases: IItem[] = [];
    private oldTitle?: string;
    private fileUploadError: string | undefined;
    private tracWikiText: string = "";
    private saving: boolean = false;
    private readUpdating: boolean = false;
    private file?: File;
    private newAliasForm!: IFormController; // initialized in the template
    private objName: string;
    private progress?: number;
    private result?: boolean;
    // What the merge panel shows: why it is shown, the texts of a merge,
    // for showing whose each line of the text is, and the text, which the
    // panel follows. As in the block editor.
    private mergeReview?: {
        message: string;
        merge?: IMergeTexts;
        conflict: boolean;
        text: string;
    };
    // Whether the user closed the panel; it is kept, with its picks, so that
    // it can be shown again.
    private mergeReviewHidden = false;
    // Used by the template.
    readonly mergeReviewSize = {
        width: `${Math.round(window.innerWidth * 0.5)}px`,
        height: null,
    };
    private textFollowTimer?: number;
    private mergeCaption = $localize`:@@parEditorMergeDiffCaption:Changes saved by others meanwhile`;
    private conflictCaption = $localize`:@@parEditorConflictDiffCaption:Unresolved conflict`;
    readonly closeLabel = $localize`:@@manageMergeReviewClose:Close`;
    readonly moreActionsLabel = $localize`:@@manageMoreActions:More actions`;
    // Whether the panels of moreActionsLabel are open at first: always for
    // an editor, and for a link to them, such as a saved ZIP link.
    readonly showMoreActions: boolean;

    constructor() {
        this.newTranslation = {
            language: "",
            title: "",
            translator: "Manual", // Default
        };
        this.accessTypes = manageglobals().accessTypes;
        this.orgs = manageglobals().orgs;
        this.item = manageglobals().curr_item;
        this.canEditAll =
            this.item.rights.editable &&
            (this.item.isFolder || this.item.fulltext !== undefined);
        const params = new URLSearchParams(window.location.search);
        this.showMoreActions =
            this.canEditAll ||
            ["#copy", "#misc"].includes(window.location.hash) ||
            [
                "destination",
                "excludeRe",
                "excludeItems",
                "preview",
                "autozip",
            ].some((name) => params.has(name));
        this.objName = capitalizeFirstLetter(getItemTypeName(this.item));
        this.newFolderName = this.item.location;
        this.newAlias = {location: this.newFolderName};

        // TODO: replace with something that remembers user's last choice
        this.wikiRoot = "https://trac.cc.jyu.fi/projects/ohj2/wiki/";

        this.hasMoreChangelog = true;
        this.newTitle = this.item.title;
        this.copyParams = {copy: this.item.id};
        this.citeParams = {cite: this.item.id};
        this.translations = [];
    }

    async $onInit() {
        if (this.item.isFolder) {
            this.newName = this.item.name;
            this.newFolderName = this.item.location;
            this.oldName = this.newName;
            this.oldFolderName = this.newFolderName;
        } else {
            this.errors = this.item.errors;
            if (this.item.fulltext !== undefined) {
                this.updateFullText(this.item.fulltext);
                void this.showStoredConflict();
            }
            if (this.item.rights.manage) {
                await this.getAliases();
                await this.getTranslations();
            }
        }
        this.setDeleteText();

        const result = await updateTranslationData(
            this.newTranslation.translator,
            this.errorMessage,
            true
        );
        this.sourceLanguages = result.source;
        this.documentLanguages = result.document;
        this.targetLanguages = result.target;
        this.translators = result.translators;
        this.availableTranslators = result.availableTransls;
        this.errorMessage = result.error;

        if (this.errorMessage != "") {
            this.translatorAvailable = false;
        }
        this.checkCannotTranslate();
    }

    /**
     * Checks for reasons why the document cannot be translated.
     */
    checkCannotTranslate() {
        const base = "The following information is missing: ";
        let reasons = base;
        if (this.findSourceDocLang() == "") {
            reasons = reasons + "Source language";
        }
        if (this.newTranslation.title == "") {
            if (!(reasons === base)) {
                reasons = reasons + ", ";
            }
            reasons = reasons + "Title";
        }
        if (this.newTranslation.language == "") {
            if (!(reasons === base)) {
                reasons = reasons + ", ";
            }
            reasons = reasons + "Target language";
        }
        if (this.notManual && !this.mayTranslate && this.translatorAvailable) {
            if (reasons === base) {
                reasons =
                    "The chosen machine translator does not support the chosen language combination.";
            }
        }
        if (!(reasons === base)) {
            this.whyCannotTranslate = reasons;
        } else {
            this.whyCannotTranslate = "";
        }
    }

    /**
     * Gets the document history by save. The list is made again only when the
     * versions have changed, as the template asks for it all the time.
     */
    getHistorySaves(): IHistorySave[] {
        const versions = this.itemAsDocument().versions;
        if (versions !== this.historyVersions) {
            this.historyVersions = versions;
            this.historySaves = groupBySave(versions);
        }
        return this.historySaves;
    }

    /**
     * Opens or closes the changes of a save, or the ones that a return has undone.
     * @param save The save.
     */
    toggleHistory(save: IHistorySave) {
        if (!this.openHistory.delete(save.key)) {
            this.openHistory.add(save.key);
        }
    }

    isHistoryOpen(save: IHistorySave): boolean {
        return this.openHistory.has(save.key) !== this.allHistoryOpen;
    }

    /**
     * Gets the change before a change of a save.
     * @param save The save.
     * @param index The index of the change in the save.
     */
    getOlderChange(
        save: IHistorySave,
        index: number
    ): IChangelogEntry | undefined {
        return save.changes[index + 1] ?? save.previous;
    }

    getOperationName(change: IChangelogEntry): string {
        return getOperationName(change);
    }

    /**
     * Gets the version where the text of a changed block can be seen: the one
     * that the change made or, for a deleted block, the one before it.
     * @param op The operation of the change.
     * @param ver The version that the change made.
     * @param previous The version before the change.
     */
    getBlockVersion(
        op: string,
        ver: [number, number],
        previous?: [number, number] | null
    ): [number, number] {
        return op === "Deleted" && previous ? previous : ver;
    }

    /**
     * Finds a block in the editor of the whole document.
     * @param parId The id of the block.
     * @returns The editor and the place of the id in its text, or undefined if
     * the text does not have the block.
     */
    private findBlockInText(parId: string) {
        const area = document.getElementById("doctext");
        if (!(area instanceof HTMLTextAreaElement)) {
            return undefined;
        }
        const place = area.value.indexOf(`id="${parId}"`);
        return place < 0 ? undefined : {area, place};
    }

    isBlockInText(parId: string) {
        return this.findBlockInText(parId) !== undefined;
    }

    /**
     * Shows a block in the editor of the whole document.
     * @param parId The id of the block.
     */
    showBlockInText(parId: string) {
        const found = this.findBlockInText(parId);
        if (!found) {
            return;
        }
        const {area, place} = found;
        // The editor may be in a closed section.
        area.closest("details")?.setAttribute("open", "");
        const start = area.value.lastIndexOf("\n", place) + 1;
        const end = area.value.indexOf("\n", place);
        selectInTextArea(area, start, end < 0 ? area.value.length : end);
    }

    allHistoryOpenChanged() {
        this.openHistory.clear();
    }

    /**
     * Searches the whole history, also the changes that have not been loaded.
     * @param text The text to search. By default the one in the search field.
     */
    async searchHistory(text?: string) {
        if (text !== undefined) {
            this.historySearchText = text;
            this.historySearchContent = false;
            this.historySearchRegexp = false;
        }
        if (!this.historySearchText.trim()) {
            this.clearHistorySearch();
            return;
        }
        const content = this.historySearchContent;
        this.changelogLoading = true;
        const r = await to(
            $http.post<IHistorySearch>(`/changelog/${this.item.id}/search`, {
                text: this.historySearchText,
                content: content,
                regexp: this.historySearchRegexp,
                ignore_case: this.historySearchIgnoreCase,
            })
        );
        this.changelogLoading = false;
        if (r.ok) {
            this.historySearch = {...r.result.data, content};
        } else {
            await showMessageDialog(r.result.data.error);
        }
    }

    clearHistorySearch() {
        this.historySearchText = "";
        this.historySearch = undefined;
    }

    async showMoreChangelog() {
        const d = this.itemAsDocument();
        const newLength = this.changelogLength + 100;
        this.changelogLoading = true;
        const r = await to(
            $http.get<{versions: IChangelogEntry[]; has_more: boolean}>(
                "/changelog/" + this.item.id + "/" + newLength
            )
        );
        this.changelogLoading = false;
        if (r.ok) {
            d.versions = r.result.data.versions;
            this.changelogLength = newLength;
            this.hasMoreChangelog = r.result.data.has_more;
        } else {
            await showMessageDialog(r.result.data.error);
        }
    }

    async showCompleteChangelog() {
        const d = this.itemAsDocument();
        this.changelogLoading = true;
        const r = await to(
            $http.get<{versions: IChangelogEntry[]}>(
                "/changelog/" + this.item.id + "/" + "complete"
            )
        );
        if (r.ok) {
            this.changelogLoading = false;
            d.versions = r.result.data.versions;
            this.hasMoreChangelog = false;
        } else {
            this.changelogLoading = false;
            await showMessageDialog(r.result.data.error);
        }
    }

    async getAliases() {
        const r = await to($http.get<IItem[]>("/alias/" + this.item.id, {}));
        if (r.ok) {
            const data = r.result.data;
            if (
                this.aliases &&
                this.aliases.length > 0 &&
                data.length > 0 &&
                data[0].path !== this.aliases[0].path
            ) {
                // The first name has changed, reload to update the links
                window.location.replace("/manage/" + data[0].path);
            } else {
                this.aliases = data;
            }
            // mark the form pristine; otherwise it will complain about required field unnecessarily
            this.newAliasForm.$setPristine();
            this.newAlias = {location: this.item.location};
        } else {
            await showMessageDialog(r.result.data.error);
        }
    }

    async getTranslations() {
        if (this.item.isFolder) {
            return [];
        }

        const r = await to(
            $http.get<IEditableTranslation[]>(
                "/translations/" + this.item.id,
                {}
            )
        );
        if (r.ok) {
            const data = r.result.data;
            this.translations = [];

            for (const tr of data) {
                const trnew = clone(tr);
                trnew.old_langid = tr.lang_id;
                trnew.old_title = tr.title;
                this.translations.push(trnew);
            }

            this.oldTitle = this.item.title;
        } else {
            await showMessageDialog(
                `Error loading translations: ${r.result.data.error}`
            );
        }

        return [];
    }

    trChanged(tr: IEditableTranslation) {
        return tr.title !== tr.old_title || tr.lang_id !== tr.old_langid;
    }

    async updateTranslation(tr: IEditableTranslation) {
        const old_lang = tr.old_langid;
        const r = await to(
            $http.post("/translation/" + tr.id, {
                new_langid: tr.lang_id,
                new_title: tr.title,
                old_title: tr.old_title,
            })
        );
        if (r.ok) {
            await this.getTranslations();
            if (tr.id === this.item.id) {
                // syncTitle does not update the current document path,
                // force page reload manually with the new translation path
                const sep = tr.old_langid == "" ? "/" : "";
                const idx = tr.path.lastIndexOf(tr.old_langid);
                const new_path = tr.path
                    .substring(0, idx)
                    .concat(sep)
                    .concat(tr.lang_id);
                window.location.replace("/manage/" + new_path);
            }
        } else {
            tr.lang_id = old_lang;
            await showMessageDialog(r.result.data.error);
        }
        this.checkTranslatability();
        this.checkCannotTranslate();
    }

    syncTitle(title: string) {
        this.item.title = title;
        this.newTitle = title;
        document.title = title + " - Manage - TIM";
        for (const t of this.translations) {
            if (t.id === this.item.id) {
                t.title = title;
                t.old_title = title;
            }
        }
    }

    async changeTitle() {
        if (!this.newTitle) {
            await showMessageDialog("Title not provided.");
            return;
        }
        const r = await to(
            $http.put("/changeTitle/" + this.item.id, {
                new_title: this.newTitle,
            })
        );
        if (r.ok) {
            this.syncTitle(this.newTitle);
        } else {
            await showMessageDialog(r.result.data.error);
        }
    }

    async renameFolder(newName: string) {
        const r = await to(
            $http.put<{new_name: string}>("/rename/" + this.item.id, {
                new_name: this.oldFolderName + "/" + newName,
            })
        );
        if (r.ok) {
            window.location.assign("/manage/" + r.result.data.new_name);
        } else {
            await showMessageDialog(r.result.data.error);
        }
    }

    async moveFolder(newLocation: string) {
        const r = await to(
            $http.put<{new_name: string}>("/rename/" + this.item.id, {
                new_name: newLocation + "/" + this.oldName,
            })
        );
        if (r.ok) {
            window.location.assign("/manage/" + r.result.data.new_name);
        } else {
            await showMessageDialog(r.result.data.error);
        }
    }

    combine(folder: string, name: string) {
        return (folder + "/" + name).replace(/(^\/+)|(\/+$)/, "");
    }

    aliasPublicClicked(alias: IAlias) {
        alias.public = !alias.public;
        alias.publicChanged = !alias.publicChanged;
    }

    aliasChanged(alias: IAlias) {
        return (
            alias.publicChanged ||
            alias.path !== this.combine(alias.location, alias.name)
        );
    }

    async addAlias(newAlias: IAlias) {
        const path = encodeURIComponent(
            this.combine(newAlias.location || "", newAlias.name)
        );
        const r = await to(
            $http.put(`/alias/${this.item.id}/${path}`, {
                public: newAlias.public,
            })
        );
        if (r.ok) {
            await this.getAliases();
        } else {
            await showMessageDialog(r.result.data.error);
        }
    }

    async removeAlias(alias: IAlias) {
        const r = await to(
            $http.delete("/alias/" + encodeURIComponent(alias.path), {})
        );
        if (r.ok) {
            await this.getAliases();
        } else {
            await showMessageDialog(r.result.data.error);
        }
    }

    async updateAlias(alias: IAlias, first: boolean) {
        const newAlias = this.combine(alias.location, alias.name);
        const r = await to(
            $http.post("/alias/" + encodeURIComponent(alias.path), {
                new_name: newAlias,
                public: alias.public,
            })
        );
        if (r.ok) {
            if (!first || newAlias === alias.path) {
                await this.getAliases();
            } else {
                location.replace("/manage/" + newAlias);
            }
        } else {
            await showMessageDialog(r.result.data.error);
        }
    }

    /**
     * Sets the right text for the document deletion button.
     */
    setDeleteText() {
        const lang_name = this.findCurrentTrDocLang(this.item.id);
        if (lang_name == "") {
            this.deleteButtonText = "Delete document";
        } else {
            this.deleteButtonText = "Delete translation: " + lang_name;
        }
    }

    /**
     * Removes the chosen document.
     * @param id the id of the document to be deleted
     */
    async deleteDocument(id: number) {
        const trDocLang = this.findCurrentTrDocLang(id);
        const deletingCurrentDoc = this.item.id == id;
        if (
            window.confirm(
                `Are you sure you want to delete this ${
                    !this.item.isFolder && trDocLang == ""
                        ? "document"
                        : "translation: " + trDocLang
                }? Deletion cannot be undone!`
            )
        ) {
            const r = await to($http.delete("/documents/" + id));
            if (r.ok) {
                if (!this.item.isFolder && deletingCurrentDoc) {
                    const originalDoc = this.item.path.substring(
                        0,
                        this.item.path.lastIndexOf("/")
                    );
                    location.replace(`/manage/${originalDoc}`);
                } else {
                    // TODO: Turn this from what's basically a page refresh to just updating the list of translations
                    location.replace(`/manage/${this.item.path}`);
                }
            } else {
                await showMessageDialog(r.result.data.error);
            }
        }
    }

    async deleteFolder() {
        if (
            window.confirm(
                `Are you sure you want to delete the folder ${this.item.path}?`
            )
        ) {
            const r = await to($http.delete(`/folders/${this.item.id}`));
            if (r.ok) {
                location.replace(`/view/${this.item.location}`);
            } else {
                await showMessageDialog(r.result.data.error);
            }
        }
    }

    async convertDocument(doc: string) {
        if (!this.wikiRoot) {
            await showMessageDialog("Wiki root missing.");
            return;
        }
        let text = this.tracWikiText;
        const wikiSource = this.wikiRoot.replace("wiki", "browser");
        // var text = this.fulltext;
        text = text.replace(/\[\[PageOutline\]\].*\n/g, ""); // remove contents
        text = text.replace(/ !([a-zA-Z])/g, " $1"); // remove cat !IsBig
        text = text.replace(/\r\n/g, "\n"); // change windows nl's
        text = text.replace(/{{{(.*?)}}}/g, "`$1`"); // change verbatim
        // text = text.replace(/{{{\n(.*?)\n}}}/, "```\n$1\n```"); // change code blocks
        text = text.replace(
            /\n{{{#!comment\n((.|\s|\S)*?)\n}}}\n/g,
            "\n#- {.comment}\n$1\n#-\n"
        ); // comments
        text = text.replace(/\n{{{\n/g, "\n#-\n```\n"); // change code blocks
        text = text.replace(/\n}}}\n/g, "\n```\n"); // change code blocks
        text = text.replace(/\n====\s+(.*?)\s+====.*\n/g, "\n#-\n#### $1\n"); // headings
        text = text.replace(/\n===\s+(.*?)\s+===.*\n/g, "\n#-\n### $1\n");
        text = text.replace(/\n==\s+(.*?)\s+==.*\n/g, "\n#-\n## $1\n");
        text = text.replace(/\n=\s+(.*?)\s+=.*\n/g, "\n#-\n# $1\n");
        // text = text.replace(/^ \d+. ', r'1.');
        const lines = text.split("\n");
        for (let i = 0; i < lines.length; i++) {
            let line = lines[i];
            if (true || line.lastIndexOf("    ", 0) !== 0) {
                line = line.replace(
                    /\[((https?|mms):\/\/[^\s\[\]]+)\s+([^\[\]]+)\]/g,
                    "[$3]($1)"
                ); // ordinary links
                line = line.replace(
                    /\[((https?|mms):\/\/[^\s\[\]]+)\s+(\[.*?\])\]/g,
                    "[$3]($1)"
                ); // links like [url [text]]
                line = line.replace(
                    /\[wiki:([^\s\[\]]+)\]/g,
                    "[$1](" + (this.wikiRoot || "") + "$1)"
                ); // [wiki:local] -> [local](URL)
                line = line.replace(
                    /\[wiki:([^\s\[\]]+)\s+([^\[\]]+)\]/g,
                    "[$2](" + (this.wikiRoot || "") + "$1)"
                ); // [wiki:local text] -> [text](URL)
                line = line.replace(
                    /\[source:([^\s\[\]]+)\s+([^\[\]]+)\]/g,
                    "[$2](" + (wikiSource || "") + "$1)"
                );
                line = line.replace(/\!(([A-Z][a-z0-9]+){2,})/, "$1");
                line = line.replace(/\'\'\'(.*?)\'\'\'/, "**$1**"); // bold
                line = line.replace(/\'\'(.*?)\'\'/, "*$1*"); // italics
            }
            lines[i] = line;
        }
        text = lines.join("\n");

        /*

         text = re.sub(r'(?m)^====\s+(.*?)\s+====.*$', r'#-\n#### \1', text)
         text = re.sub(r'(?m)^===\s+(.*?)\s+===.*$', r'#-\n### \1', text)
         text = re.sub(r'(?m)^==\s+(.*?)\s+==.*$', r'#-\n## \1', text)
         text = re.sub(r'(?m)^=\s+(.*?)\s+=.*$', r'#-\n# \1', text)
         #text = re.sub(r'^       * ', r'****', text)
         #text = re.sub(r'^     * ', r'***', text)
         #text = re.sub(r'^   * ', r'**', text)
         #text = re.sub(r'^ * ', r'*', text)
         text = re.sub(r'^ \d+. ', r'1.', text)

         a = []
         for line in text.split('\n'):
         if True or not line.startswith('    '):
         line = re.sub(r'\[(https?://[^\s\[\]]+)\s([^\[\]]+)\]', r'[\2](\1)', line)
         line = re.sub(r'\[(wiki:[^\s\[\]]+)\s([^\[\]]+)\]', r'[\2](/\1/)', line)
         line = re.sub(r'\!(([A-Z][a-z0-9]+){2,})', r'\1', line)
         line = re.sub(r'\'\'\'(.*?)\'\'\'', r'*\1*', line)
         line = re.sub(r'\'\'(.*?)\'\'', r'_\1_', line)
         line = re.sub(r'\(/wiki:', r'(https://trac.cc.jyu.fi/projects/ohj2/wiki/', line)
         a.append(line)
         text = '\n'.join(a)
         */
        // this.tracWikiText = text;
        this.fulltext = text;
    }

    hasTextChanged() {
        const d = this.itemAsDocument();
        return d.fulltext !== this.fulltext;
    }

    updateFullText(txt: string) {
        this.fulltext = txt.trim();
        const d = this.itemAsDocument();
        d.fulltext = this.fulltext;
    }

    itemAsDocument() {
        if (this.item.isFolder) {
            const message =
                "Current item is unexpectedly folder instead of document";
            void showMessageDialog(message);
            throw new Error(message);
        }
        return this.item;
    }

    async saveDocument() {
        const d = this.itemAsDocument();
        if (this.saving || !this.hasTextChanged()) {
            return;
        }
        this.errors = undefined;
        this.saving = true;
        this.closeSaveError();
        const sent = this.fulltext ?? "";
        const r = await to<
            IHttpResponse<IManageResponse>,
            {data: {error: string; is_warning?: boolean}}
        >(
            $http.post<IManageResponse>(`/update/${this.item.id}`, {
                fulltext: this.fulltext,
                original: d.fulltext,
                version: d.versions[0],
            })
        );
        if (r.ok) {
            let data = r.result.data;
            if (data.duplicates.length > 0) {
                const renameResult = await to2(
                    showRenameDialog({
                        duplicates: data.duplicates,
                    })
                );
                if (renameResult.ok && isManageResponse(renameResult.result)) {
                    data = renameResult.result;
                }
            }
            this.updateFullText(data.fulltext);
            d.versions = data.versions;
            this.saving = false;
            await this.showMergeNotice(data, sent);
        } else {
            const data = r.result.data;
            this.saving = false;
            if (data.is_warning) {
                if (
                    window.confirm(
                        data.error +
                            "\n\nDo you still wish to save the document?"
                    )
                ) {
                    await this.saveDocumentWithWarnings();
                }
            } else {
                await this.showSaveError(data.error);
            }
        }
    }

    /**
     * Shows why a save failed. The dialog is closed when saving again, so
     * that an error that is still there is seen in a new dialog.
     *
     * @param message The error.
     */
    private async showSaveError(message: string) {
        const {MessageDialogComponent} = await import(
            "tim/ui/message-dialog.component"
        );
        const dialog = await angularDialog.open(MessageDialogComponent, {
            message,
            modal: false,
        });
        this.saveErrorDialog = dialog;
        await to2(dialog.result);
        if (this.saveErrorDialog === dialog) {
            this.saveErrorDialog = undefined;
        }
    }

    private closeSaveError() {
        if (this.saveErrorDialog && !this.saveErrorDialog.isClosed()) {
            this.saveErrorDialog.dismiss();
        }
        this.saveErrorDialog = undefined;
    }

    /**
     * Shows in the merge panel what a merge with changes that someone else
     * saved after this page loaded the document did to the text sent, or
     * the conflict notes left in the saved text; otherwise closes it.
     *
     * @param data The response to the save.
     * @param sent The text that the user saved.
     */
    private async showMergeNotice(data: IManageResponse, sent: string) {
        if (!data.merged) {
            await this.showStoredConflict();
            return;
        }
        if (data.saved === false && data.editor_text !== undefined) {
            // The saved text becomes the base of the next save, and the
            // editor gets the merged text, with notes on any conflicts.
            this.fulltext = data.editor_text.trim();
            await this.showMergeReview(
                data.conflicts
                    ? $localize`:@@manageMergedConflicts:The document was changed by someone else after you opened it, partly in the same blocks. Nothing was saved yet: the editor now has both changes, and the conflicts are marked in the text. Resolve them, delete the markings and save again.`
                    : $localize`:@@manageMergedReview:The document was changed by someone else after you opened it. Nothing was saved yet: the editor now has your changes merged with theirs. Check the text and save again.`,
                {mine: sent, theirs: data.fulltext, base: data.base_text}
            );
            return;
        }
        // Both made the same changes, so the text is as the user saved it.
        await this.showMergeReview(
            $localize`:@@manageMerged:The document was changed by someone else after you opened it. Your changes were merged with theirs.`
        );
    }

    /**
     * Shows the merge panel, detached and beside the text the first time,
     * so that the text stays in view.
     *
     * @param message Why the panel is shown.
     * @param merge The texts of a merge, if the save was merged.
     */
    private async showMergeReview(message: string, merge?: IMergeTexts) {
        $injector.loadNewModules([
            (await import("tim/editor/merge-review.component"))
                .mergeReviewModule.name,
        ]);
        const detached = new TimStorage(
            MERGE_REVIEW_KEY + "detach",
            iots.boolean
        );
        if (detached.get() === undefined) {
            detached.set(true);
            new TimStorage(
                MERGE_REVIEW_KEY,
                iots.type({top: iots.string, left: iots.string})
            ).set({
                top: "60px",
                left: `${Math.round(window.innerWidth * 0.45)}px`,
            });
        }
        // A new panel, so that it is not minimized even if an earlier one was.
        this.mergeReview = undefined;
        this.mergeReviewHidden = false;
        await $timeout();
        const text = this.fulltext ?? "";
        this.mergeReview = {
            message,
            merge,
            conflict: conflictVersions(text) !== undefined,
            text,
        };
        $rootScope.$applyAsync();
    }

    /**
     * Shows the conflict notes of the text, so that they are seen before
     * editing, or closes the panel if there are none.
     */
    private async showStoredConflict() {
        const text = this.fulltext ?? "";
        if (!conflictVersions(text)) {
            this.mergeReview = undefined;
            return;
        }
        await this.showMergeReview(
            $localize`:@@parEditorStoredConflict:The text has conflicts that were saved earlier. Pick the versions below, or edit the conflict lines in the editor, and save. They can be resolved one at a time: the ones not resolved may stay in the text until a later save.`
        );
    }

    get mergeDiffCaption() {
        return this.mergeReview?.conflict
            ? this.conflictCaption
            : this.mergeCaption;
    }

    closeMergeReview() {
        this.mergeReviewHidden = true;
    }

    showHiddenMergeReview() {
        this.mergeReviewHidden = false;
    }

    get showMergeReviewLabel() {
        return this.mergeReview?.conflict
            ? $localize`:@@manageShowConflicts:Show the conflicts`
            : $localize`:@@manageShowMerge:Show the merge`;
    }

    /** Lets the merge panel follow the text after typing pauses. */
    fullTextChanged() {
        if (!this.mergeReview) {
            return;
        }
        window.clearTimeout(this.textFollowTimer);
        this.textFollowTimer = window.setTimeout(() => {
            if (this.mergeReview) {
                this.mergeReview = {
                    ...this.mergeReview,
                    text: this.fulltext ?? "",
                };
                $rootScope.$applyAsync();
            }
        }, TEXT_FOLLOW_MS);
    }

    /**
     * Selects the lines of a conflict note in the text area and scrolls them
     * to its top. Wrapped lines make line counts wrong, so the height of the
     * text before the note is measured in a hidden copy of the text area.
     */
    showConflictInText(range: ILineRange) {
        const area = document.getElementById("doctext");
        if (!(area instanceof HTMLTextAreaElement)) {
            return;
        }
        const [start, end] = lineOffsets(area.value, range.start, range.end);
        selectInTextArea(area, start, end);
    }

    /**
     * Puts the versions picked in the panel in the text. The picks were made
     * of the text that the panel last got; if the text changed after that,
     * the panel gets the new text and nothing is done.
     */
    applyConflictChoices(change: IConflictApply) {
        if (!this.mergeReview) {
            return;
        }
        if ((this.fulltext ?? "") === change.source) {
            this.fulltext = change.text;
        }
        this.mergeReview = {...this.mergeReview, text: this.fulltext ?? ""};
        $rootScope.$applyAsync();
        // The button that was clicked may go with the notes, and the text
        // is checked and saved next.
        document.getElementById("doctext")?.focus({preventScroll: true});
    }

    async saveDocumentWithWarnings() {
        const d = this.itemAsDocument();
        this.saving = true;
        const r = await to(
            $http.post<IManageResponse>("/update/" + this.item.id, {
                fulltext: this.fulltext,
                ignore_warnings: true,
                original: d.fulltext,
                version: d.versions[0],
            })
        );
        this.saving = false;
        if (r.ok) {
            const data = r.result.data;
            const sent = this.fulltext ?? "";
            this.updateFullText(data.fulltext);
            d.versions = data.versions;
            await this.showMergeNotice(data, sent);
        } else {
            await this.showSaveError(r.result.data.error);
        }
    }

    async markAllAsRead() {
        this.readUpdating = true;
        const r = await to($http.put("/read/" + this.item.id, {}));
        this.readUpdating = false;
        if (r.ok) {
            // nothing to do
        } else {
            await showMessageDialog("Could not mark the document as read.");
        }
    }

    /**
     * Updates the list of available languages when translator is changed.
     */
    async updateManageTranslatorLanguages() {
        const result = await updateTranslatorLanguages(
            this.newTranslation.translator
        );
        if (result.ok) {
            this.targetLanguages = [];
            this.sourceLanguages = [];
            this.targetLanguages.push(...result.result.target);
            this.sourceLanguages.push(...result.result.source);
            this.translatorAvailable = true;
            this.errorMessage = "";
        } else {
            this.translatorAvailable = false;
            this.errorMessage = result.result;
        }

        this.notManualCheck();
        this.checkTranslatability();
    }

    async createTranslation() {
        if (this.newTranslation.translator != "Manual") {
            this.translationInProgress = true;
        }

        const r = await to(
            $http.post<IDocument>(
                `/translate/${this.item.id}/${this.newTranslation.language}/${this.newTranslation.translator}`,
                {
                    doc_title: this.newTranslation.title,
                }
            )
        );
        if (r.ok) {
            const data = r.result.data;
            if (this.newTranslation.translator != "Manual") {
                await $http.post(`/markTranslated/${data.id}`, {
                    doc_id: data.id,
                });
            }
            redirectToItem(data);
        } else {
            this.translationInProgress = false;
            await showMessageDialog(r.result.data.error);
        }
    }

    /**
     * Finds the language of the translation document the given ID refers to.
     * @param id the id of the translation document
     * @returns The current translation document's language or nothing if not found or is source document.
     */
    findCurrentTrDocLang(id: number) {
        return (
            this.translations.find((tr) => tr.id == id && tr.id != tr.src_docid)
                ?.lang_id ?? ""
        );
    }

    /**
     * Finds the language of the source document in the translations list.
     * @returns the source document's language or an empty string if for some reason was not found
     */
    findSourceDocLang() {
        return (
            this.translations.find((tr) => tr.id == tr.src_docid)?.lang_id ?? ""
        );
    }

    /**
     * Checks whether the translator chosen for the document is Manual (in which case a translator language is not
     * shown) or not.
     */
    notManualCheck() {
        if (this.newTranslation.translator == "Manual") {
            this.notManual = false;
            this.translatorAvailable = true;
            return;
        }
        this.notManual = true;
    }

    /**
     * Checks if the document can be translated automatically.
     * TODO: Change the value of target language dropdown to ILanguage object rather than just the code and
     * handle finding languages with .find or .includes or something?
     * @returns Whether or not the document can be translated automatically with the selected translator
     */
    checkTranslatability() {
        let targetFound = false;
        if (this.newTranslation.translator == "Manual") {
            this.mayTranslate = false;
        } else {
            const src_lang = this.findSourceDocLang();
            for (const target of this.targetLanguages) {
                if (target.code == this.newTranslation.language) {
                    targetFound = true;
                    break;
                }
            }
            if (targetFound) {
                for (const source of this.sourceLanguages) {
                    if (source.code == src_lang) {
                        this.mayTranslate = true;
                        this.checkCannotTranslate();
                        return;
                    }
                }
            }
        }
        this.mayTranslate = false;
        this.checkCannotTranslate();
    }

    loggedIn() {
        return Users.isLoggedIn();
    }

    /**
     * Returns the path to a document specified by doc_id
     * @param doc_id
     */
    getTranslationPath(doc_id: number) {
        return (
            this.translations.find((tr) => tr.id == doc_id)?.path ??
            this.item.path
        );
    }
}

timApp.component("timManage", {
    controller: PermCtrl,
    templateUrl: "/static/templates/manage.html",
});
