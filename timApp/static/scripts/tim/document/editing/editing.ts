/* eslint-disable no-bitwise */
import type {IScope} from "angular";
import $ from "jquery";
import {CURSOR} from "tim/editor/BaseParEditor";
import type {IPluginInfoResponse} from "tim/editor/parCompiler";
import {
    afterAction,
    beforeAction,
    compileWithViewctrl,
    ParCompiler,
    replaceAction,
} from "tim/editor/parCompiler";
import type {PareditorController} from "tim/editor/pareditor";
import type {IModalInstance} from "tim/ui/dialog";
import {documentglobals} from "tim/util/globals";
import {$http, $timeout} from "tim/util/ngimport";
import {
    empty,
    getViewName,
    isMobileDevice,
    markPageDirty,
    TimStorage,
    to,
    to2,
} from "tim/util/utils";
import {openEditor} from "tim/editor/pareditorOpen";
import {getCurrentEditor} from "tim/editor/editorScope";
import {showDiffDialog} from "tim/document/showDiffDialog";
import {
    isManageResponse,
    showRenameDialog,
} from "tim/document/editing/showRenameDialog";
import {showMessageDialog} from "tim/ui/showMessageDialog";
import {canUseSeparateWindow, showTextWindow} from "tim/ui/mirrorWindow";
import * as t from "io-ts";
import {UserSelection} from "tim/document/editing/userSelection";
import {Paragraph} from "tim/document/structure/paragraph";
import {Area} from "tim/document/structure/area";
import type {HelpPar} from "tim/document/structure/helpPar";
import {ParSelection} from "tim/document/editing/parSelection";
import {
    getExplicitSelection,
    getMinimalUnbrokenSelection,
    UnbrokenSelection,
} from "tim/document/editing/unbrokenSelection";
import {ParContext} from "tim/document/structure/parContext";
import {DerefOption} from "tim/document/structure/derefOption";
import {enumPars, nextParContext} from "tim/document/structure/iteration";
import {enumDocParts, PreambleIteration} from "tim/document/structure/parsing";
import {ReferenceParagraph} from "tim/document/structure/referenceParagraph";
import {
    createParContext,
    getParContainerElem,
} from "tim/document/structure/create";
import {
    getContextualAreaInfo,
    ParAreaInclusionKind,
} from "tim/document/structure/areaContext";
import {replaceTemplateValues} from "tim/ui/showTemplateReplaceDialog";
import type {
    IMenuFunctionEntry,
    MenuFunctionList,
} from "tim/document/viewutils";
import {withKey} from "tim/document/viewutils";
import type {ViewCtrl} from "tim/document/viewctrl";
import {handleUnread} from "tim/document/readings";
import {
    canEditChatMessage,
    canEditPar,
    canSeeSource,
    getElementByParId,
} from "tim/document/parhelpers";
import {onClick} from "tim/document/eventhandlers";
import type {
    EditPosition,
    IExtraData,
    IParResponse,
    ITags,
} from "tim/document/editing/edittypes";
import {
    EditType,
    extraDataForServer,
    isParNotSaved,
} from "tim/document/editing/edittypes";
import type {IParNotSavedResponse} from "tim/document/editing/edittypes";
import {showConfirm} from "tim/ui/showConfirmDialog";
import type {ICreateItemDialogParams} from "tim/item/showCreateItemDialog";
import {showCreateItem} from "tim/item/showCreateItemDialog";
import type {IMergeTexts} from "tim/editor/lineorigin";

/**
 * Returns the texts of a merge of a save, for showing whose each line of
 * the text is, or undefined if the save was not merged.
 *
 * @param mine The text that the user saved.
 * @param r The response to the save.
 */
function mergeTexts(
    mine: string,
    r: {base_text?: string; theirs_text?: string}
): IMergeTexts | undefined {
    return r.theirs_text !== undefined
        ? {mine, theirs: r.theirs_text, base: r.base_text}
        : undefined;
}

export interface IParEditorOptions {
    // The line where the cursor is placed in the text of the block, from 1.
    cursorLine?: number;
    forcedClasses?: string[];
    showDelete?: boolean;
    showSettings?: boolean;
    localSaveTag?: string;
    initialText?: string;
    /** Scrolls to the new block after saving, if it is not seen. */
    showSaved?: boolean;
}

export enum SelectionUpdateType {
    AllowShrink,
    DontAllowShrink,
}

export enum ParMenuHandlePosition {
    Left = 0,
    Right = 1,
}

function prepareOptions(
    $this: HTMLElement,
    saveTag: string
): [ParContext, IParEditorOptions] {
    const par = createParContext($($this).closest(".par")[0]);
    const text = par.par.htmlElement.querySelector("pre")?.textContent;
    let forcedClasses: string[] = [];
    const forceAttr = par.par.attrs.forceclass;
    if (forceAttr) {
        forcedClasses = forceAttr.split(" ");
    }
    return [
        par,
        {
            localSaveTag: saveTag,
            initialText: text ?? undefined,
            forcedClasses: forcedClasses,
        },
    ];
}

function getReplyButton() {
    return documentglobals().docSettings.edit_buttons?.find(
        (b) => b.action === "add_below"
    );
}

/**
 * Returns the class that tells the level of a reply when a number is added to
 * it. The server has the same rule in get_level_class.
 */
function getLevelClass() {
    return getReplyButton()?.level_class ?? "chatReply";
}

/**
 * Returns the level of a message: 0 if it is not a reply.
 * @param par The message.
 * @param levelClass The start of the class that tells the level.
 */
function getMessageLevel(par: ParContext, levelClass: string) {
    let level = 0;
    for (const c of par.getClasses()) {
        const end = c.substring(levelClass.length);
        if (c.startsWith(levelClass) && /^\d+$/.test(end)) {
            level = Math.max(level, parseInt(end, 10));
        }
    }
    return level;
}

/**
 * Returns the last block of the replies to a message, with their replies, or
 * the message if it has no replies.
 * @param par The message.
 * @param levelClass The start of the class that tells the level.
 */
function getLastReply(par: ParContext, levelClass: string) {
    const level = getMessageLevel(par, levelClass);
    let last = par;
    let next = nextParContext(par);
    while (next && getMessageLevel(next, levelClass) > level) {
        last = next;
        next = nextParContext(next);
    }
    return last;
}

export function getNextId(params: EditPosition) {
    return params.type === EditType.Edit
        ? params.pars.next()?.originalPar.id
        : params.type === EditType.AddAbove
        ? params.par.originalPar.id
        : params.type === EditType.AddBelow
        ? nextParContext(params.par)?.originalPar.id
        : undefined;
}

export class EditingHandler {
    public viewctrl: ViewCtrl;
    public sc: IScope;
    private currentEditor?: PareditorController;
    private editorLoad?: Promise<IModalInstance<PareditorController>>;
    selection?: UserSelection;
    createItemVisible = false;

    constructor(sc: IScope, view: ViewCtrl) {
        this.sc = sc;
        this.viewctrl = view;
        this.viewctrl.editing = false;

        if (this.viewctrl.item.rights.editable) {
            onClick(".addBottom", (_$this, _e) => {
                this.viewctrl.closePopupIfOpen();
                this.toggleParEditor({type: EditType.AddBottom}, {});
            });

            onClick(".addAbove", ($this, e) => {
                this.viewctrl.closePopupIfOpen();
                const [par, options] = prepareOptions($this[0], "addAbove");
                return this.showAddParagraphAbove(
                    e.originalEvent,
                    par,
                    options
                );
            });

            onClick(".replacePar", ($this, _e) => {
                const [par, options] = prepareOptions($this[0], "addAbove");
                const selection = UnbrokenSelection.explicit(par);
                this.viewctrl.closePopupIfOpen();
                this.toggleParEditor(
                    {type: EditType.Edit, pars: selection},
                    {
                        ...options,
                        initialText: options.initialText ?? "",
                    }
                );
            });

            onClick(".addTemplateAbove", ($this, e) => {
                this.viewctrl.closePopupIfOpen();
                const [par, options] = prepareOptions(
                    $this[0],
                    "addTemplateAbove"
                );

                return (async () => {
                    await this.addParagraph(
                        e.originalEvent,
                        EditType.AddAbove,
                        par,
                        options
                    );
                    if ($this.hasClass("refreshAfterAdd")) {
                        location.reload();
                    }
                })();
            });

            onClick(".addTemplateBelow", ($this, e) => {
                this.viewctrl.closePopupIfOpen();
                const [par, options] = prepareOptions(
                    $this[0],
                    "addTemplateBelow"
                );
                return (async () => {
                    await this.addParagraph(
                        e.originalEvent,
                        EditType.AddBelow,
                        par,
                        options
                    );
                    if ($this.hasClass("refreshAfterAdd")) {
                        location.reload();
                    }
                })();
            });

            onClick(".addBelow", ($this, e) => {
                this.viewctrl.closePopupIfOpen();
                const [par, options] = prepareOptions($this[0], "addBelow");

                let place = par;
                if (documentglobals().docSettings.edit_buttons) {
                    const levelClass = getLevelClass();
                    const level = getMessageLevel(par, levelClass);
                    options.forcedClasses?.push(
                        `${levelClass}${level + 1}`,
                        levelClass,
                        "chat",
                        ...(getReplyButton()?.classes?.match(/[^\s.]+/g) ?? [])
                    );
                    if (getReplyButton()?.place === "level_last") {
                        place = getLastReply(par, levelClass);
                        options.showSaved = true;
                    }
                }

                return this.showAddParagraphBelow(
                    e.originalEvent,
                    place,
                    options
                );
            });

            onClick(".editChat", ($this, e) => {
                this.viewctrl.closePopupIfOpen();
                const [par, options] = prepareOptions($this[0], "addBelow");

                if (!canEditChatMessage(this.viewctrl.item, par)) {
                    return;
                }

                options.forcedClasses?.push("chat");
                const selection = UnbrokenSelection.explicit(par);
                return this.toggleParEditor(
                    {type: EditType.Edit, pars: selection},
                    options
                );
            });

            onClick(".deleteChat", ($this, e) => {
                this.viewctrl.closePopupIfOpen();
                const [par, _] = prepareOptions($this[0], "addBelow");

                if (!canEditChatMessage(this.viewctrl.item, par)) {
                    return;
                }

                const selection = UnbrokenSelection.explicit(par);

                const docId = this.viewctrl.docId;
                const parId = par.par.id;
                return this.deleteChatMessage(docId, parId, selection, par);
            });

            onClick(".pasteBottom", (_$this, e) => {
                this.viewctrl.closePopupIfOpen();
                this.viewctrl.clipboardHandler.pasteAbove(
                    e.originalEvent,
                    undefined,
                    false
                );
            });

            onClick(".pasteRefBottom", (_$this, e) => {
                this.viewctrl.closePopupIfOpen();
                this.viewctrl.clipboardHandler.pasteAbove(
                    e.originalEvent,
                    undefined,
                    true
                );
            });
        }
        onClick(".createItem", ($this, _e) => {
            if (this.createItemVisible) {
                return;
            }
            this.viewctrl.closePopupIfOpen();
            const [_, options] = prepareOptions($this[0], "addAbove");
            let itemParams: ICreateItemDialogParams | undefined;
            if (options.initialText) {
                try {
                    itemParams = JSON.parse(
                        options.initialText
                    ) as ICreateItemDialogParams;
                } catch {}
            }
            this.createItemVisible = true;
            showCreateItem(itemParams).finally(() => {
                this.createItemVisible = false;
            });
        });
    }

    private async deleteChatMessage(
        docId: number,
        parId: string,
        selection: UnbrokenSelection,
        par: ParContext
    ) {
        const confirmDi = window.confirm(
            $localize`Are you sure you want to delete this message?`
        );
        let parClassesString = "";
        for (const c of par.getClasses()) {
            parClassesString += "." + c + " ";
        }
        parClassesString += ".deletedChat";
        const text = `#- {${parClassesString}}\n${this.getDeleteReplaceText()}`;

        if (!confirmDi) {
            return;
        }

        const extraData = {
            docId: docId,
            id: parId,
            tags: {},
        };
        const params: EditPosition = {
            type: EditType.Edit,
            pars: selection,
        };
        // A mistake that is corrected at once leaves no mark.
        const removed = await to(
            $http.post<{kept?: boolean}>(`/deleteParagraph/${docId}`, {
                par: parId,
                only_new_message: true,
            })
        );
        if (!removed.ok) {
            await showMessageDialog(removed.result.data.error);
            return;
        }
        if (!removed.result.data.kept) {
            this.handleDelete(params);
            return;
        }
        const r = await to(
            $http.post<IParResponse>("/postParagraph/", {
                text: text,
                par: parId,
                docId: docId,
                tags: {},
                view: getViewName(),
            })
        );
        if (!r.ok) {
            throw Error("deleteChat failed");
            // return {error: r.result.data.error};
        } else {
            const saveData = r.result.data;
            if (
                saveData.duplicates &&
                saveData.duplicates.length > 0 &&
                saveData.new_par_ids != null
            ) {
                const res = await to2(
                    showRenameDialog({
                        duplicates: saveData.duplicates,
                        extraData,
                        new_par_ids: saveData.new_par_ids,
                        original_par: saveData.original_par,
                    })
                );
                if (res.ok && !isManageResponse(res.result)) {
                    this.addSavedParToDom(res.result, params);
                } else {
                    this.addSavedParToDom(saveData, params);
                }
            } else {
                this.addSavedParToDom(saveData, params);
            }
            if (saveData.warnings && saveData.warnings.length > 0) {
                const chs = "Changes made:<br>\n" + saveData.warnings;
                await showMessageDialog(chs);
            }
        }
    }

    /**
     * Markdown of edit_buttons.
     * @private
     */
    private getEditButtonsText() {
        const buttons = documentglobals().docSettings.edit_buttons;
        if (buttons === undefined) {
            return "";
        }
        let buttonsText = "";
        for (const button of buttons) {
            if (button.action === "add_below") {
                buttonsText += `[${button.text}]{.timButton .addBelow}\n`;
            } else if (button.action === "edit_chat") {
                buttonsText += `[${button.text}]{.timButton .editChat}\n`;
            } else if (button.action === "delete_chat") {
                buttonsText += `[${button.text}]{.timButton .deleteChat}\n`;
            }
        }
        // return "    \\\n" + buttonsText;
        return "\n\\\n" + buttonsText;
    }

    /**
     * Get text to replace paragraph content when chat message is deleted.
     * @private
     */
    private getDeleteReplaceText() {
        const buttons = documentglobals().docSettings.edit_buttons;
        const defaultText = $localize`Deleted`;
        if (buttons === undefined) {
            return defaultText;
        }
        for (const button of buttons) {
            if (button.action === "delete_chat") {
                return button.deleteText === undefined
                    ? defaultText
                    : button.deleteText;
            }
        }
        return defaultText;
    }

    setSelection(s: UserSelection | undefined) {
        this.selection = s;
        $(".par.lightselect").removeClass("lightselect");
        $(".par.selected").removeClass("selected");
        $(".par.marked").removeClass("marked");
        if (s) {
            getMinimalUnbrokenSelection(s.sel.start, s.sel.end).addClass(
                "marked"
            );
        }
    }

    /**
     * Opens the editor of the block that the URL tells: editpar is the id of
     * the block and editline the line for the cursor. The parameters are
     * removed from the URL, so that reloading does not open the editor again.
     */
    async openEditorFromUrl() {
        const url = new URL(location.href);
        const parId = url.searchParams.get("editpar");
        if (!parId) {
            return;
        }
        const line = parseInt(url.searchParams.get("editline") ?? "", 10);
        url.searchParams.delete("editpar");
        url.searchParams.delete("editline");
        window.history.replaceState(undefined, document.title, url.href);
        if (!this.viewctrl.item.rights.editable) {
            return;
        }
        await $timeout();
        const element = document.getElementById(parId);
        if (!element?.classList.contains("par")) {
            await showMessageDialog(
                $localize`:@@editBlockNotFound:The block to edit is not on this page.`
            );
            return;
        }
        const par = createParContext(element);
        await this.toggleParEditor(
            {
                type: EditType.Edit,
                pars: getMinimalUnbrokenSelection(par, par),
            },
            {cursorLine: line > 0 ? line : undefined}
        );
    }

    async toggleParEditor(params: EditPosition, options: IParEditorOptions) {
        if (getCurrentEditor() || this.viewctrl.editing || this.editorLoad) {
            await showMessageDialog("Some editor is already open.");
            return;
        }
        // All the ways to open the editor come here. The server checks the
        // blocks of a larger selection when it is saved.
        if (
            params.type === EditType.Edit &&
            !params.pars.hasMultiple() &&
            !canEditPar(this.viewctrl.item, params.pars.start)
        ) {
            await showMessageDialog("You cannot edit this paragraph.");
            return;
        }
        let areaStart;
        let areaEnd;
        const caption =
            params.type === EditType.Edit ? "Edit paragraph" : "Add paragraph";
        let url: string;
        // What the editor edits; after a save that keeps the editor open,
        // the saved blocks.
        let position = params;
        const ctx = params.type === EditType.Edit ? params.pars : undefined;
        const parNextId = getNextId(params);

        if (
            params.type === EditType.Edit &&
            (params.pars.hasMultiple() || params.pars.forceIds)
        ) {
            areaStart = params.pars.start.originalPar.id;
            areaEnd = params.pars.end.originalPar.id;
            url = "/postParagraph/";
            options.showDelete = true;
        } else {
            // TODO: Use same route (postParagraph) for both cases, determine logic based on given parameters
            if (params.type !== EditType.Edit) {
                url = "/newParagraph/";
                options.showDelete = false;
            } else {
                url = "/postParagraph/";
                options.showDelete = true;
            }
        }

        const tagKeys: Array<keyof ITags> = ["markread"];
        const tagsDescs: Array<{name: keyof ITags; desc: string}> = [
            {name: "markread", desc: "Mark as read"},
        ];
        const tags: ITags = {markread: false};
        if (this.viewctrl.isTranslation()) {
            tagKeys.push("marktranslated");
            tagsDescs.push({
                name: "marktranslated",
                desc: "Mark as translated/checked",
            });
        }
        for (const k of tagKeys) {
            tags[k] = new TimStorage(k, t.boolean).get() ?? false;
        }

        const extraData: IExtraData = {
            area_end: areaEnd,
            area_start: areaStart,
            docId: this.viewctrl.docId, // current document id
            forced_classes: options.forcedClasses,
            par: ctx?.start, // the id of paragraph on which the editor was opened
            par_next: parNextId, // the id of the paragraph that follows par or null if par is the last one
            tags,
        };
        let initialText = "";
        let cursorPos;
        if (options.initialText !== undefined) {
            initialText = options.initialText;
            initialText = await replaceTemplateValues(initialText);
            cursorPos = initialText.indexOf(CURSOR);
            initialText = initialText.replace(CURSOR, "");
        } else if (options.showDelete && ctx) {
            const r = await this.getBlock(ctx, ctx.forceIds);
            if (r.ok) {
                initialText = r.result.data.text;
                extraData.version = r.result.data.version;
                extraData.opened_version = r.result.data.version;
            } else {
                await showMessageDialog(
                    `Failed to open editor: ${r.result.data.error}`
                );
                return;
            }
        }
        if (options.cursorLine !== undefined) {
            const lines = initialText.split("\n");
            cursorPos = lines
                .slice(0, options.cursorLine - 1)
                .reduce((pos, line) => pos + line.length + 1, 0);
            cursorPos = Math.min(cursorPos, initialText.length);
        }
        this.viewctrl.editing = true;

        let firstChatLine = "";
        let isChatMessage = false;
        if (documentglobals().docSettings.edit_buttons) {
            if (options.forcedClasses?.includes("chat")) {
                isChatMessage = true;
                // remove first line while editing chat message
                // #- {.chat forceclass="chat"}
                const firstLineEnd = initialText.indexOf("\n");
                if (firstLineEnd !== -1) {
                    firstChatLine = initialText.substring(0, firstLineEnd + 1);
                    initialText = initialText.substring(firstLineEnd + 1);
                }

                // remove buttons while editing chat message
                initialText = initialText.replace(
                    this.getEditButtonsText(),
                    ""
                );
            }
        }
        this.editorLoad = openEditor({
            viewCtrl: this.viewctrl,
            extraData,
            initialText,
            defaultSize: "lg",
            options: {
                caption,
                deleteMsg: `
This will delete the whole ${
                    ctx?.hasMultiple() ? "area" : "paragraph"
                } from the document. Are you sure?

(If you only want to remove selected text, use backspace.)`,
                localSaveTag: options.localSaveTag ?? "par",
                showDelete: options.showDelete,
                // Chat messages and edit buttons change the text around
                // the save, so the editor would not show what was saved.
                allowStayOpen:
                    !isChatMessage &&
                    !(
                        documentglobals().docSettings.edit_buttons &&
                        options.localSaveTag === "addBelow"
                    ),
                showUpload: true,
                showImageUpload: true,
                showDocumentImport: true,
                showPlugins: true,
                cursorPosition: cursorPos,
                showSettings:
                    options.showSettings ??
                    (params.type === EditType.Edit
                        ? params.pars.start.isSetting()
                        : false),
                tags: tagsDescs,
                touchDevice: isMobileDevice(),
            },
            deleteCb: async () => {
                const r = await to(
                    $http.post<IParResponse>(
                        `/deleteParagraph/${this.viewctrl.docId}`,
                        extraDataForServer(extraData)
                    )
                );
                if (!r.ok) {
                    return {error: r.result.data.error};
                } else {
                    this.handleDelete(position);
                }
                return {};
            },
            previewCb: async (text, proofread) => {
                const r = await to(
                    $http.post<IPluginInfoResponse>(
                        `/preview/${this.viewctrl.docId}`,
                        {
                            text,
                            proofread,
                            ...extraDataForServer(extraData),
                        }
                    )
                );
                if (!r.ok) {
                    throw Error("preview failed");
                }
                return r.result.data;
            },
            saveCb: async (text, data, stayOpen) => {
                if (
                    documentglobals().docSettings.edit_buttons &&
                    isChatMessage
                ) {
                    text = firstChatLine + text;
                    text = text + this.getEditButtonsText();
                } else if (
                    documentglobals().docSettings.edit_buttons &&
                    options.localSaveTag === "addBelow"
                ) {
                    text = text + this.getEditButtonsText();
                }
                let r = await to(
                    $http.post<IParResponse | IParNotSavedResponse>(url, {
                        text,
                        ...extraDataForServer(data),
                        view: getViewName(),
                    })
                );
                if (r.ok && isParNotSaved(r.result.data)) {
                    const notSaved = r.result.data;
                    // The next save is based on the current version.
                    data.version = notSaved.version;
                    extraData.version = notSaved.version;
                    // The difference shows moved blocks as deleted, so
                    // tell that they are only elsewhere.
                    const movedOut = notSaved.moved_out?.length
                        ? " " +
                          $localize`:@@parEditorMovedOut:Others moved these blocks out of the area, and they stay where they were moved: ${notSaved.moved_out.join(
                              ", "
                          )}:blocks:.`
                        : "";
                    if (notSaved.conflicts) {
                        return {
                            error:
                                $localize`:@@parEditorMergedConflicts:Someone else changed these blocks after you opened the editor. Nothing was saved yet: the editor now has both changes, and the conflicts are marked in the text. Resolve them, delete the markings and save again.` +
                                movedOut,
                            text: notSaved.editor_text ?? undefined,
                            merge: mergeTexts(text, notSaved),
                        };
                    }
                    if (notSaved.merged) {
                        return {
                            message:
                                $localize`:@@parEditorMergedReview:Someone else changed these blocks after you opened the editor. Nothing was saved yet: the editor now has your changes merged with theirs, and the difference shows what they changed. Check the text and save again.` +
                                movedOut,
                            text: notSaved.editor_text ?? undefined,
                            merge: mergeTexts(text, notSaved),
                        };
                    }
                    if (
                        !notSaved.confirm_delete ||
                        !(await showConfirm(
                            $localize`:@@parEditorConfirmDeleteTitle:Delete blocks added by others?`,
                            $localize`:@@parEditorConfirmDelete:You are deleting blocks that someone else added or moved to this area while you were editing: ${notSaved.confirm_delete.join(
                                ", "
                            )}:blocks:. Delete them?`
                        ))
                    ) {
                        return {keepOpen: true};
                    }
                    r = await to(
                        $http.post<IParResponse | IParNotSavedResponse>(url, {
                            text,
                            ...extraDataForServer(data),
                            confirm_delete: true,
                            view: getViewName(),
                        })
                    );
                    if (r.ok && isParNotSaved(r.result.data)) {
                        return {
                            error: $localize`:@@parEditorChangedAgain:The blocks were changed again; try saving again.`,
                        };
                    }
                }
                if (!r.ok) {
                    return {error: r.result.data.error};
                }
                const saveData = r.result.data as IParResponse;
                let domData = saveData;
                if (
                    saveData.duplicates &&
                    saveData.duplicates.length > 0 &&
                    saveData.new_par_ids != null
                ) {
                    const res = await to2(
                        showRenameDialog({
                            duplicates: saveData.duplicates,
                            extraData,
                            new_par_ids: saveData.new_par_ids,
                            original_par: saveData.original_par,
                        })
                    );
                    if (res.ok && !isManageResponse(res.result)) {
                        domData = res.result;
                    }
                }
                const mergedMessage = saveData.merged
                    ? $localize`:@@parEditorMerged:Someone else changed these blocks after you opened the editor. Your changes were merged with theirs.`
                    : undefined;
                const movedSaved = saveData.moved_saved?.join(", ");
                const movedMessage = movedSaved
                    ? $localize`:@@parEditorMovedSaved:Others moved these blocks out of the area, and they were saved where they were moved: ${movedSaved}:blocks:. Reload the page to see them there.`
                    : undefined;
                if (stayOpen && saveData.par_ids?.length) {
                    await this.savedParsToDom(domData, position);
                    const next = await this.editSavedPars(
                        saveData.par_ids,
                        extraData
                    );
                    if (next) {
                        position = next.position;
                        url = "/postParagraph/";
                        const warnings = saveData.warnings
                            ? $localize`:@@parEditorChangesMade:Changes made:` +
                              " " +
                              saveData.warnings.replace(/<[^>]*>/g, " ")
                            : undefined;
                        return {
                            savedText: next.text,
                            merge: mergeTexts(text, saveData),
                            message: [mergedMessage, movedMessage, warnings]
                                .filter((m) => m)
                                .join(" "),
                        };
                    }
                    // The saved blocks were not found: the editor closes.
                    return {};
                }
                this.addSavedParToDom(domData, position, options.showSaved);
                if (saveData.warnings && saveData.warnings.length > 0) {
                    const chs = "Changes made:<br>\n" + saveData.warnings;
                    await showMessageDialog(chs);
                }
                const message = [mergedMessage, movedMessage]
                    .filter((m) => m)
                    .join(" ");
                if (message) {
                    await showMessageDialog(message);
                }
                return {};
            },
            unreadCb: async () => {
                await handleUnread(position);
            },
        });
        const awaited = await this.editorLoad;
        this.currentEditor = await awaited.dialogInstance.promise;
        await to(awaited.result);
        this.currentEditor = undefined;
        this.editorLoad = undefined;
        this.viewctrl.editing = false;
    }

    private async getBlock(sel: ParSelection, forceIds: boolean = false) {
        return await to(
            $http.get<{text: string; version: [number, number]}>(
                `/getBlock/${this.viewctrl.docId}/${sel.start.originalPar.id}`,
                {
                    params:
                        sel.hasMultiple() || forceIds
                            ? {
                                  area_start: sel.start.originalPar.id,
                                  area_end: sel.end.originalPar.id,
                              }
                            : undefined,
                }
            )
        );
    }

    findSettingsPars(ignores: string[] = []) {
        const pars = enumDocParts(
            PreambleIteration.Exclude,
            getParContainerElem()
        );
        const found = [];
        for (const p of pars) {
            if (
                p instanceof Paragraph &&
                p.isSetting() &&
                !ignores.includes(p.attrs.settings)
            ) {
                found.push(p);
            } else if (
                p instanceof ReferenceParagraph &&
                p.original.isTranslation() &&
                p.original.isSetting()
            ) {
                found.push(p.original);
            } else {
                break;
            }
        }
        if (found.length > 0) {
            const first = found[0];
            const last = found[found.length - 1];
            return getMinimalUnbrokenSelection(
                new ParContext(first),
                new ParContext(last)
            );
        }
    }

    hasNonSettingsPars() {
        for (const p of enumPars(DerefOption.Deref)) {
            if (!p.isSetting()) {
                return true;
            }
        }
        return false;
    }

    async insertHelpPar() {
        await $timeout();
        const helpPar = $(`
<div class="par"
     id="HELP_PAR"
     t=""
     attrs="{}">
    <div class="parContent">
        <tim-help-par-content></tim-help-par-content>
    </div>
    <div class="editline" title="Click to open edit menu"></div>
    <div class="readline read"></div>
</div>
`);
        getParContainerElem()!.prepend(helpPar[0]);
        await compileWithViewctrl(helpPar, this.viewctrl.scope, this.viewctrl);
    }

    async editSettingsPars() {
        const pars = this.findSettingsPars(["counters"]);
        if (!pars) {
            const iter = enumDocParts(
                PreambleIteration.Exclude,
                getParContainerElem()
            ).next();
            let ctx;
            const docPart = (!iter.done && iter.value) || undefined;
            if (docPart) {
                ctx = new ParContext(docPart.getFirstOrigPar());
            }

            await this.toggleParEditor(
                ctx
                    ? {type: EditType.AddAbove, par: ctx}
                    : {type: EditType.AddBottom},
                {
                    initialText: `\`\`\` {settings=""}
auto_number_headings: 0${CURSOR}
\`\`\``,
                    showSettings: true,
                }
            );
        } else {
            await this.toggleParEditor(
                {type: EditType.Edit, pars: pars},
                {showSettings: true}
            );
        }
    }

    showEditWindow(_e: MouseEvent, sel: UnbrokenSelection) {
        this.toggleParEditor({type: EditType.Edit, pars: sel}, {});
    }

    /**
     * Opens the editor on the selected blocks, if there is a selection.
     *
     * @returns False if there is no selection.
     */
    editCurrentSelection(): boolean {
        const s = this.selection;
        if (!s) {
            return false;
        }
        const sel = getMinimalUnbrokenSelection(s.sel.start, s.sel.end);
        sel.forceIds = true;
        void this.toggleParEditor({type: EditType.Edit, pars: sel}, {});
        return true;
    }

    /**
     * Opens the editor on one block, as Edit of its menu does.
     *
     * @returns False if the block cannot be edited.
     */
    editBlock(par: ParContext): boolean {
        if (!par.isActionable() || !canEditPar(this.viewctrl.item, par)) {
            return false;
        }
        const isTranslation = this.viewctrl.isTranslation();
        const {refAreaInclusion} = getContextualAreaInfo(par);
        const area = this.areaOfBlock(par);
        let sel: UnbrokenSelection;
        if (
            isTranslation ||
            par.isDeletableOnItsOwn() ||
            refAreaInclusion === ParAreaInclusionKind.IsStart ||
            refAreaInclusion === ParAreaInclusionKind.IsEnd ||
            !area
        ) {
            // Translations are always edited by block.
            sel = isTranslation
                ? getExplicitSelection(par)
                : getMinimalUnbrokenSelection(par, par);
        } else {
            sel = area.sel.sel;
        }
        this.showEditWindow(new MouseEvent("click"), sel);
        return true;
    }

    /**
     * Returns the area whose start or end a block is, with a selection of
     * the area, as its menu shows the area entries for it.
     */
    areaOfBlock(
        par: ParContext
    ): {sel: UserSelection<UnbrokenSelection>; area: Area} | undefined {
        const {areasBeforeRef, areasAfterRef} = getContextualAreaInfo(par);
        let found:
            | {sel: UserSelection<UnbrokenSelection>; area: Area}
            | undefined;
        if (areasAfterRef.length === 0) {
            for (const ctx of areasBeforeRef) {
                if (ctx instanceof Area && ctx.isStartOrEnd(par.par)) {
                    found = {
                        sel: new UserSelection(
                            getMinimalUnbrokenSelection(
                                new ParContext(ctx.startPar.par),
                                new ParContext(ctx.endPar.par)
                            ),
                            par
                        ),
                        area: ctx,
                    };
                }
            }
        }
        return found;
    }

    /**
     * Adds a block above or below a block, as Add paragraph above of its
     * menu does.
     *
     * @returns False if the document cannot be edited.
     */
    addBlock(par: ParContext, below: boolean): boolean {
        if (!this.viewctrl.item.rights.editable) {
            return false;
        }
        void this.toggleParEditor(
            {par, type: below ? EditType.AddBelow : EditType.AddAbove},
            {}
        );
        return true;
    }

    editSelection(_e: MouseEvent, sel: UnbrokenSelection) {
        sel.forceIds = true;
        this.toggleParEditor({type: EditType.Edit, pars: sel}, {});
    }

    handleDelete(position: EditPosition) {
        void this.viewctrl.updateDocument(() => {
            if (position.type === EditType.Edit) {
                position.pars.remove();
            }
            this.viewctrl.areaHandler.cancelSelection();
        });
    }

    async addParagraph(
        _e: MouseEvent,
        type: EditType.AddAbove | EditType.AddBelow,
        par: ParContext,
        options: IParEditorOptions = {}
    ) {
        const text = await replaceTemplateValues(
            options.initialText ?? "New paragraph"
        );
        const params: EditPosition = {
            type,
            par: par,
        };
        const next = getNextId(params);
        const data: IExtraData = {
            docId: this.viewctrl.docId,
            par_next: next,
            tags: {
                markread: true,
            },
        };
        const r = await to(
            $http.post<IParResponse>("/newParagraph/", {
                text,
                ...extraDataForServer(data),
                view: getViewName(),
            })
        );
        if (r.ok) {
            this.addSavedParToDom(r.result.data, params);
        } else {
            await showMessageDialog(
                $localize`Could not add paragraph: ${r.result.data}`
            );
        }
    }

    showAddParagraphAbove(
        _e: MouseEvent,
        par: ParContext,
        options: IParEditorOptions = {}
    ) {
        this.toggleParEditor({type: EditType.AddAbove, par: par}, options);
    }

    showAddParagraphBelow(
        _e: MouseEvent,
        par: ParContext,
        options: IParEditorOptions = {}
    ) {
        this.toggleParEditor({type: EditType.AddBelow, par: par}, options);
    }

    /**
     * Puts a saved block on the page.
     * @param data The answer of the server.
     * @param position Where the block was saved.
     * @param show Whether to scroll to a block that was added below another.
     */
    addSavedParToDom(data: IParResponse, position: EditPosition, show = false) {
        void this.savedParsToDom(data, position, show);
    }

    /**
     * Makes an editor that stays open after a save edit the saved blocks:
     * its next save is based on their version and replaces them, and it gets
     * their text from the server, which has any changes that the save was
     * merged with. Blocks that a save split from one get their ids in the
     * text, as when an area is edited.
     *
     * @param ids The saved blocks, in order.
     * @param extraData The data of the editor, changed in place.
     * @returns What the editor edits now and its text, or undefined if the
     *     blocks are not on the page.
     */
    private async editSavedPars(ids: string[], extraData: IExtraData) {
        const find = (id: string) =>
            getParContainerElem().querySelector(`.par[id="${CSS.escape(id)}"]`);
        const first = find(ids[0]);
        const last = find(ids[ids.length - 1]);
        if (!first || !last) {
            return undefined;
        }
        const pars = getMinimalUnbrokenSelection(
            createParContext(first),
            createParContext(last)
        );
        const multiple = ids.length > 1;
        pars.forceIds = multiple;
        const r = await this.getBlock(pars, multiple);
        if (!r.ok) {
            return undefined;
        }
        extraData.par = pars.start;
        extraData.area_start = multiple ? ids[0] : undefined;
        extraData.area_end = multiple ? ids[ids.length - 1] : undefined;
        extraData.version = r.result.data.version;
        extraData.opened_version = r.result.data.version;
        const position: EditPosition = {type: EditType.Edit, pars};
        return {position, text: r.result.data.text};
    }

    private savedParsToDom(
        data: IParResponse,
        position: EditPosition,
        show = false
    ) {
        return this.viewctrl.updateDocument(async () => {
            let par: JQuery;
            let action: (e: JQuery, c: JQuery) => void;
            switch (position.type) {
                case EditType.Edit:
                    action = replaceAction;
                    par = $(position.pars.removeAllButFirst());
                    break;
                case EditType.CommentAction:
                    action = replaceAction;
                    par = $(position.par.par.htmlElement);
                    break;
                case EditType.AddBottom:
                    action = afterAction;
                    par = $(".addBottomContainer").prev();
                    break;
                case EditType.AddAbove:
                    par = $(
                        position.par.getElementForInsert(EditType.AddAbove)
                    );
                    action = beforeAction;
                    break;
                default:
                    par = $(
                        position.par.getElementForInsert(EditType.AddBelow)
                    );
                    action = afterAction;
                    break;
            }

            await ParCompiler.compileAndDOMAction(
                action,
                par,
                data,
                this.viewctrl.scope,
                this.viewctrl
            );

            this.viewctrl.docVersion = data.version;
            this.viewctrl.areaHandler.cancelSelection();
            this.removeDefaultPars();
            markPageDirty();
            if (show) {
                par.last()[0]?.nextElementSibling?.scrollIntoView({
                    block: "nearest",
                });
            }
        });
    }

    getParEditor(): PareditorController | undefined {
        return this.currentEditor;
    }

    goToEditor() {
        const editor = this.getParEditor();
        if (!editor) {
            void showMessageDialog("Editor is no longer open.");
            return;
        }
        const dg = editor.getDraggable();
        if (dg.isMinimized()) {
            dg.toggleMinimize();
        }
        editor.scrollIntoView();
    }

    closeAndSave(e: MouseEvent, par: ParContext) {
        const editor = this.getParEditor();
        if (!editor) {
            void showMessageDialog("Editor is no longer open.");
            return;
        }
        editor.saveClicked();
        this.viewctrl.parmenuHandler.showOptionsWindow(e, par);
    }

    closeWithoutSaving(e: MouseEvent, par: ParContext) {
        const editor = this.getParEditor();
        if (!editor) {
            void showMessageDialog("Editor is no longer open.");
            return;
        }
        editor.cancelClicked();
        this.viewctrl.parmenuHandler.showOptionsWindow(e, par);
    }

    isQST(par: ParContext): boolean {
        return par.par.attrs.plugin === "qst";
    }

    /**
     * Checks whether given paragraph is a controller with a custom menu entry
     * @param par - Paragraph to inspect
     * @param editable - whether user can edit the paragraph
     * TODO: Add support for multiple options per controller
     */
    getParMenuEntry(
        par: ParContext,
        editable: boolean
    ): IMenuFunctionEntry | undefined {
        if (!editable) {
            return undefined;
        }
        return this.viewctrl.getParMenuEntry(par)?.getMenuEntry();
    }

    getViewSourceEditorMenuEntry(
        par: ParContext,
        parEditable: boolean = false
    ): IMenuFunctionEntry {
        return {
            desc: "View source",
            func: async () => {
                // With several screens the source opens in a window of its
                // own, which must be opened before any await.
                const textWindow = canUseSeparateWindow()
                    ? showTextWindow()
                    : undefined;
                const r = await this.getBlock(new ParSelection(par, par));
                if (r.ok) {
                    const text = r.result.data.text;
                    // The first line tells the windows of blocks apart.
                    const first = text.trim().split("\n")[0].slice(0, 60);
                    if (
                        textWindow &&
                        (await textWindow.show(`Source: ${first}`, text))
                    ) {
                        return;
                    }
                    await showDiffDialog({
                        left: text,
                        right: text,
                        title: "Source",
                        showToolbar: false,
                    });
                } else {
                    textWindow?.close();
                    await showMessageDialog("Failed to get paragraph markdown");
                }
            },
            show: parEditable || canSeeSource(this.viewctrl.item, par),
        };
    }

    getEditorFunctions(par: ParContext | HelpPar): MenuFunctionList {
        if (par.isHelp) {
            return [
                this.getAddParagraphItem({type: EditType.AddBottom}),
                this.getAddQuestionItem({type: EditType.AddBottom}),
                this.getAddLectureQuestionItem({type: EditType.AddBottom}),
            ];
        }
        const parEditable = canEditPar(this.viewctrl.item, par);
        const qstPar = this.isQST(par);
        const customParMenuEntry = this.getParMenuEntry(par, parEditable);
        const fns: MenuFunctionList = [];
        fns.push(this.getViewSourceEditorMenuEntry(par, parEditable));
        const showSingleParFns = par.isDeletableOnItsOwn();
        const isTranslation = this.viewctrl.isTranslation();
        const {areasAfterRef, refAreaInclusion} = getContextualAreaInfo(par);
        const areaWithSel = this.areaOfBlock(par);

        if (this.viewctrl.editing) {
            fns.push(
                {
                    func: () => this.goToEditor(),
                    desc: "Go to editor",
                    show: true,
                },
                {
                    func: (e) => this.closeAndSave(e, par),
                    desc: "Close editor and save",
                    show: true,
                },
                {
                    func: (e) => this.closeWithoutSaving(e, par),
                    desc: "Close editor and cancel",
                    show: true,
                }
            );
        } else if (this.selection != null && documentglobals().editMode) {
            const s = this.selection;
            const minSel = getMinimalUnbrokenSelection(s.sel.start, s.sel.end);
            fns.push(
                {
                    func: (e) => this.editSelection(e, minSel),
                    desc: "Edit selection",
                    title: withKey("Edit selection", "Ctrl+E"),
                    show: true,
                },
                {
                    func: (e) =>
                        this.viewctrl.areaHandler.createArea(e, minSel),
                    desc: "Create area",
                    title: withKey("Create area", "Alt+A"),
                    show: true,
                },
                {
                    func: (e) =>
                        this.viewctrl.clipboardHandler.copySelection(e, minSel),
                    desc: "Copy selection",
                    title: withKey(
                        "Copy selection to the TIM clipboard",
                        "Ctrl+C"
                    ),
                    show: true,
                },
                {
                    func: () => this.viewctrl.areaHandler.cancelSelection(),
                    desc: "Cancel selection",
                    title: withKey("Cancel selection", "Esc"),
                    show: true,
                },
                {
                    func: (e) =>
                        this.viewctrl.clipboardHandler.cutSelection(e, minSel),
                    desc: "Cut selection",
                    title: withKey(
                        "Cut selection to the TIM clipboard",
                        "Ctrl+X"
                    ),
                    show: parEditable,
                    // Apart from Copy, which is near to it.
                    spacingBefore: 8,
                }
            );
        } else {
            const addAbovePos: EditPosition = {
                par: par,
                type: EditType.AddAbove,
            };
            fns.push(
                {
                    func: (e) =>
                        this.viewctrl.notesHandler.showNoteWindow(e, par),
                    desc: "Comment/note",
                    title: withKey("Comment/note", "Alt+N"),
                    show: this.viewctrl.item.rights.can_comment,
                },
                {
                    func: () => {
                        const w = window.open(
                            `/view/${par.par.docId}#${par.par.id}`
                        );
                        if (w) {
                            w.focus();
                        }
                    },
                    desc: "Follow reference",
                    show: par.isReference() || areasAfterRef.length > 0,
                }
            );
            if (
                refAreaInclusion === ParAreaInclusionKind.Outside ||
                refAreaInclusion === ParAreaInclusionKind.IsStart
            ) {
                fns.push(this.getAddParagraphItem(addAbovePos));
            }
            if (
                isTranslation ||
                showSingleParFns ||
                refAreaInclusion === ParAreaInclusionKind.IsStart ||
                refAreaInclusion === ParAreaInclusionKind.IsEnd
            ) {
                fns.push({
                    func: (e) =>
                        this.showEditWindow(
                            e,
                            // Translation files are always referenced by paragraph, so it's better to edit each paragraph instead of trying to resolve an area
                            isTranslation
                                ? getExplicitSelection(par)
                                : getMinimalUnbrokenSelection(par, par)
                        ),
                    desc: "Edit",
                    title: withKey("Edit block", "Ctrl+E"),
                    show: parEditable,
                });
            } else if (areaWithSel) {
                const temp = areaWithSel;
                fns.push({
                    func: (e) => {
                        this.showEditWindow(e, temp.sel.sel);
                    },
                    desc: `Edit area '${areaWithSel.area.areaname}'`,
                    title: withKey("Edit area", "Ctrl+E"),
                    show: parEditable,
                });
            }
            if (customParMenuEntry) {
                fns.push(customParMenuEntry);
            }
            if (showSingleParFns) {
                fns.push(
                    {
                        func: (e) =>
                            this.viewctrl.clipboardHandler.copyPar(e, par),
                        desc: "Copy",
                        title: withKey(
                            "Copy block to the TIM clipboard",
                            "Ctrl+C"
                        ),
                        show: documentglobals().editMode !== "area",
                    },
                    {
                        func: (e) =>
                            this.viewctrl.clipboardHandler.cutPar(e, par),
                        desc: "Cut",
                        title: withKey(
                            "Cut block to the TIM clipboard",
                            "Ctrl+X"
                        ),
                        // Apart from Copy, which is near to it.
                        spacingBefore: 8,
                        show:
                            documentglobals().editMode === "par" && parEditable,
                    }
                );
            } else if (areaWithSel) {
                const temp = areaWithSel;
                fns.push(
                    {
                        func: (e) => {
                            this.viewctrl.clipboardHandler.copySelection(
                                e,
                                temp.sel.sel
                            );
                        },
                        desc: `Copy area '${areaWithSel.area.areaname}'`,
                        title: withKey(
                            "Copy area to the TIM clipboard",
                            "Ctrl+C"
                        ),
                        show: parEditable,
                    },
                    {
                        func: (e) => {
                            this.viewctrl.clipboardHandler.cutSelection(
                                e,
                                temp.sel.sel
                            );
                        },
                        desc: `Cut area '${areaWithSel.area.areaname}'`,
                        title: withKey(
                            "Cut area to the TIM clipboard",
                            "Ctrl+X"
                        ),
                        // Apart from Copy, which is near to it.
                        spacingBefore: 8,
                        show: parEditable,
                    }
                );
            }
            if (refAreaInclusion !== ParAreaInclusionKind.Inside) {
                fns.push(
                    {
                        func: (e) =>
                            this.viewctrl.clipboardHandler.showPasteMenu(
                                e,
                                par
                            ),
                        desc: "Paste...",
                        title: withKey(
                            "Paste from the TIM clipboard",
                            "Ctrl+V"
                        ),
                        show: documentglobals().editMode != null,
                        closeAfter: false,
                    },
                    {
                        func: (e) =>
                            this.viewctrl.clipboardHandler.showMoveMenu(e, par),
                        desc: "Move here...",
                        show: documentglobals().allowMove,
                    },
                    {
                        func: (e) =>
                            this.viewctrl.areaHandler.removeAreaMarking(e, par),
                        desc: "Remove area marking",
                        show: documentglobals().editMode === "area",
                    }
                );
            }
            if (isTranslation) {
                fns.push({
                    func: (e) =>
                        this.markParagraphChecked(
                            e,
                            par,
                            isTranslation
                                ? getExplicitSelection(par)
                                : getMinimalUnbrokenSelection(par, par)
                        ),
                    desc: "Mark as checked",
                    show: this.viewctrl.item.rights.editable,
                });
            }
            if (
                refAreaInclusion === ParAreaInclusionKind.Outside ||
                refAreaInclusion === ParAreaInclusionKind.IsStart
            ) {
                fns.push(this.getAddQuestionItem(addAbovePos));
            }
            fns.push(
                {
                    func: (e) => this.viewctrl.questionHandler.editQst(e, par),
                    desc: "Edit question",
                    show:
                        /* this.viewctrl.lectureMode && */ parEditable &&
                        qstPar && // TODO: Condition also that par is a question
                        !par.originalPar.isTranslation(),
                    // TODO: getQuestionByParId is able to find the question,
                    //  but saving breaks the translation reference
                },
                this.getAddLectureQuestionItem(addAbovePos),
                {
                    func: (e) =>
                        this.viewctrl.areaHandler.startSelection(e, par),
                    desc: "Start selection",
                    title: withKey(
                        "Start selection",
                        "Shift+click or Shift+Alt+↓"
                    ),
                    show:
                        documentglobals().editMode === "par" &&
                        this.selection == null,
                }
            );
        }

        fns.push({
            func: empty,
            desc: "Close menu",
            title: withKey(
                "Close menu. Shift+right click opens the menu of the browser",
                "Esc"
            ),
            show: true,
        });

        fns.push({
            func: (_e) => {
                this.viewctrl.editMenuOnLeft = !this.viewctrl.editMenuOnLeft;
                this.saveEditMenuPos(this.viewctrl.editMenuOnLeft);
                this.updateEditBarState();
                this.viewctrl.notesHandler.updateBadgeState();
            },
            desc: this.viewctrl.editMenuOnLeft
                ? "Move menu to right"
                : "Move menu to left",
            show: true,
            allowAsDefault: false,
            spacingBefore: 5,
        });
        return fns;
    }

    async saveEditMenuPos(value: boolean) {
        const pos = value
            ? ParMenuHandlePosition.Left
            : ParMenuHandlePosition.Right;
        await to($http.post(`/settings/save/parmenupos/${pos}`, {}));
    }

    updateEditBarState() {
        document.documentElement.style.setProperty(
            "--editline-display",
            this.viewctrl.editMenuOnLeft ? "block" : "none"
        );
    }

    private getAddParagraphItem(pos: EditPosition) {
        return {
            func: () => this.toggleParEditor(pos, {}),
            desc: "Add paragraph above",
            title:
                pos.type === EditType.AddAbove
                    ? withKey("Add paragraph above", "Alt+Enter")
                    : undefined,
            show: this.viewctrl.item.rights.editable,
        };
    }

    private getAddLectureQuestionItem(pos: EditPosition): IMenuFunctionEntry {
        return {
            func: (e) =>
                this.viewctrl.questionHandler.addQuestion(e, pos, true),
            desc: "Add lecture question above",
            show:
                this.viewctrl.lectureCtrl.lectureSettings.lectureMode &&
                this.viewctrl.item.rights.editable,
        };
    }

    private getAddQuestionItem(pos: EditPosition): IMenuFunctionEntry {
        return {
            func: (e) =>
                this.viewctrl.questionHandler.addQuestion(e, pos, false),
            desc: "Add question above",
            show: this.viewctrl.item.rights.editable,
        };
    }

    /**
     * Marks the paragraph checked.
     * @param _e the mouse event leading to this
     * @param par info on the paragraph to be marked
     * @param sel the selection for the paragraph
     */
    async markParagraphChecked(
        _e: MouseEvent,
        par: ParContext,
        sel: UnbrokenSelection
    ) {
        const parId = par.originalPar.id;
        const docId = this.viewctrl.item.id;
        const r = await to(
            $http.post<IParResponse>(`/markChecked/${docId}/${parId}`, {})
        );
        if (r.ok) {
            this.addSavedParToDom(r.result.data, {
                type: EditType.Edit,
                pars: sel,
            });
        }
    }

    removeDefaultPars() {
        getElementByParId("HELP_PAR").remove();
    }

    updateSelection(
        par: ParContext,
        userSelection: UserSelection,
        type: SelectionUpdateType
    ) {
        const anchor = userSelection.anchor;
        const sortFn = (a: ParContext, b: ParContext) => {
            const mask = b.par.htmlElement.compareDocumentPosition(
                a.par.htmlElement
            );
            if (mask & Node.DOCUMENT_POSITION_PRECEDING) {
                return -1;
            }
            if (mask & Node.DOCUMENT_POSITION_FOLLOWING) {
                return 1;
            }
            return 0;
        };

        let newsel;
        if (type === SelectionUpdateType.DontAllowShrink) {
            const ctxs = [
                userSelection.sel.start,
                userSelection.sel.end,
                par,
            ].sort(sortFn);
            newsel = new ParSelection(ctxs[0], ctxs[2]);
        } else {
            const ctxs = [anchor, par].sort(sortFn);
            newsel = new ParSelection(ctxs[0], ctxs[1]);
        }
        this.setSelection(new UserSelection(newsel, anchor));
    }
}
