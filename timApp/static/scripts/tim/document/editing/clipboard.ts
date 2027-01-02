import type {IScope} from "angular";
import * as t from "io-ts";
import type {MenuFunctionList} from "tim/document/viewutils";
import {showMessageDialog} from "tim/ui/showMessageDialog";
import type {UnbrokenSelection} from "tim/document/editing/unbrokenSelection";
import {getMinimalUnbrokenSelection} from "tim/document/editing/unbrokenSelection";
import type {ParContext} from "tim/document/structure/parContext";
import {createParContext} from "tim/document/structure/create";
import {
    getContextualAreaInfo,
    ParAreaInclusionKind,
} from "tim/document/structure/areaContext";
import {Area} from "tim/document/structure/area";
import {Users} from "tim/user/userService";
import {$http} from "tim/util/ngimport";
import {empty, TimStorage, to} from "tim/util/utils";
import {getElementByParId} from "tim/document/parhelpers";
import type {ViewCtrl} from "tim/document/viewctrl";
import type {IParResponse} from "tim/document/editing/edittypes";
import {EditType} from "tim/document/editing/edittypes";
import {confirmCut} from "tim/document/editing/confirmCut";

/** How a paste as a reference refers to the document. */
const RefStyle = t.keyof({relative: null, full: null, id: null});
type RefStyle = t.TypeOf<typeof RefStyle>;
const refStyleStorage = new TimStorage("pasteRefStyle", RefStyle);

export type ClipboardMetaResponse =
    | {
          area_name?: string;
          disable_ref: boolean;
          disable_content: boolean;
          last_action?: "copy" | "cut" | "paste";
          empty: false;
      }
    | {empty: true};

export interface IClipboardMeta {
    area_name?: string;
    allowPasteRef: boolean;
    allowPasteContent: boolean;
    last_action?: "copy" | "cut" | "paste";
    empty: boolean;
}

interface IClipBoardResponse {
    doc_ver: [number, number];
    pars: Array<{id: string}>;
}

export class ClipboardHandler {
    public sc: IScope;
    public viewctrl: ViewCtrl;

    constructor(sc: IScope, view: ViewCtrl) {
        this.sc = sc;
        this.viewctrl = view;
    }

    async showPasteMenu(e: MouseEvent, parOrArea: ParContext) {
        this.viewctrl.parmenuHandler.showPopupMenu(e, parOrArea, {
            actions: await this.getPasteFunctions(parOrArea),
            contenturl: "/clipboard",
            editbutton: false,
            save: false,
        });
    }

    showMoveMenu(e: MouseEvent, parOrArea: ParContext) {
        this.viewctrl.parmenuHandler.showPopupMenu(e, parOrArea, {
            actions: this.getMoveFunctions(parOrArea),
            contenturl: "/clipboard",
            editbutton: false,
            save: false,
        });
    }

    async deleteFromSource(s: ParContext) {
        const r = await to(
            $http.post<IClipBoardResponse>(
                "/clipboard/deletesrc/" + this.viewctrl.docId,
                {}
            )
        );
        if (!r.ok) {
            await showMessageDialog(r.result.data.error);
            return;
        }
        const pars = r.result.data.pars;
        if (pars.length > 0) {
            const firstPar = pars[0].id;
            const lastPar = pars[pars.length - 1].id;
            this.viewctrl.editingHandler.handleDelete({
                pars: getMinimalUnbrokenSelection(
                    createParContext(getElementByParId(firstPar)[0]),
                    createParContext(getElementByParId(lastPar)[0])
                ),
                type: EditType.Edit,
            });
        }
    }

    async moveAbove(e: MouseEvent, parOrArea: ParContext) {
        const r = await to(
            $http.post<IParResponse>(
                "/clipboard/paste/" + this.viewctrl.docId,
                {
                    par_before: parOrArea.par.id,
                }
            )
        );
        if (!r.ok) {
            await showMessageDialog(r.result.data.error);
            return;
        }

        this.viewctrl.editingHandler.addSavedParToDom(r.result.data, {
            type: EditType.AddAbove,
            par: parOrArea,
        });
        this.deleteFromSource(parOrArea);
    }

    async moveBelow(e: MouseEvent, parOrArea: ParContext) {
        const r = await to(
            $http.post<IParResponse>(
                "/clipboard/paste/" + this.viewctrl.docId,
                {
                    par_after: parOrArea.par.id,
                }
            )
        );
        if (!r.ok) {
            await showMessageDialog(r.result.data.error);
            return;
        }

        this.viewctrl.editingHandler.addSavedParToDom(r.result.data, {
            type: EditType.AddBelow,
            par: parOrArea,
        });
        this.deleteFromSource(parOrArea);
    }

    async pasteAbove(
        e: MouseEvent,
        parOrArea: ParContext | undefined,
        asRef: boolean,
        refStyle: RefStyle = "id"
    ) {
        const r = await to(
            $http.post<IParResponse>(
                "/clipboard/paste/" + this.viewctrl.docId,
                {
                    par_before: parOrArea ? parOrArea.originalPar.id : null,
                    as_ref: asRef,
                    ref_path: refStyle === "id" ? null : refStyle,
                }
            )
        );
        if (!r.ok) {
            await showMessageDialog(r.result.data.error);
            return;
        }

        this.viewctrl.editingHandler.addSavedParToDom(
            r.result.data,
            parOrArea
                ? {
                      type: EditType.AddAbove,
                      par: parOrArea,
                  }
                : {type: EditType.AddBottom}
        );
    }

    async pasteBelow(
        e: MouseEvent,
        parOrArea: ParContext,
        asRef: boolean,
        refStyle: RefStyle = "id"
    ) {
        const r = await to(
            $http.post<IParResponse>(
                "/clipboard/paste/" + this.viewctrl.docId,
                {
                    par_after: parOrArea.originalPar.id,
                    as_ref: asRef,
                    ref_path: refStyle === "id" ? null : refStyle,
                }
            )
        );
        if (!r.ok) {
            await showMessageDialog(r.result.data.error);
            return;
        }

        this.viewctrl.editingHandler.addSavedParToDom(r.result.data, {
            type: EditType.AddBelow,
            par: parOrArea,
        });
    }

    async updateClipboardStatus() {
        if (!Users.isLoggedIn()) {
            this.viewctrl.clipMeta.allowPasteContent = false;
            this.viewctrl.clipMeta.allowPasteRef = false;
            return;
        }

        const r = await to(
            $http.get<ClipboardMetaResponse>("/clipboardstatus", {})
        );
        if (!r.ok) {
            this.viewctrl.clipMeta.allowPasteContent = false;
            this.viewctrl.clipMeta.allowPasteRef = false;
            return;
        }
        if (r.result.data.empty) {
            this.viewctrl.clipMeta = {
                allowPasteContent: false,
                allowPasteRef: false,
                empty: true,
            };
        } else {
            this.viewctrl.clipMeta = {
                allowPasteContent: !r.result.data.disable_content,
                allowPasteRef: !r.result.data.disable_ref,
                area_name: r.result.data.area_name,
                empty: false,
                last_action: r.result.data.last_action,
            };
        }
    }

    async getPasteFunctions(par: ParContext): Promise<MenuFunctionList> {
        await this.updateClipboardStatus();
        const {refAreaInclusion} = getContextualAreaInfo(par);
        const isOutside = refAreaInclusion === ParAreaInclusionKind.Outside;
        const isStart = refAreaInclusion === ParAreaInclusionKind.IsStart;
        const isEnd = refAreaInclusion === ParAreaInclusionKind.IsEnd;
        const {allowPasteRef, allowPasteContent} = this.viewctrl.clipMeta;
        // Relative paths keep working when the course is copied or moved, so
        // they are the default; the choice is remembered.
        let style: RefStyle = refStyleStorage.get() ?? "relative";
        const styles: {value: RefStyle; desc: string; title: string}[] = [
            {
                value: "relative",
                desc: "relative path",
                title: "Such as ../koti. Keeps working when the course folder is copied, moved or transferred to another TIM. A full path is used if the documents are not in the same top folder, or in the same user's folder.",
            },
            {
                value: "full",
                desc: "full path",
                title: "Works also in another TIM that has the document in the same path, but breaks if the document is moved or renamed.",
            },
            {
                value: "id",
                desc: "id",
                title: "Keeps working when the document is moved or renamed, but only in this TIM. A copy of the course still refers to the original.",
            },
        ];
        const choices: MenuFunctionList = styles.map((s, i) => ({
            func: () => {
                style = s.value;
                refStyleStorage.set(s.value);
            },
            desc: s.desc,
            title: s.title,
            show: allowPasteRef,
            heading: i === 0 ? "Reference by" : undefined,
            choice: {group: "pasteRefStyle", checked: s.value === style},
        }));
        const group = (
            heading: string,
            show: boolean,
            paste: (e: MouseEvent, asRef: boolean) => unknown
        ): MenuFunctionList => {
            const entries: MenuFunctionList = [
                {
                    func: (e) => paste(e, true),
                    desc: "Reference",
                    title: "Pastes references to the copied paragraphs, chosen above.",
                    show: show && allowPasteRef,
                },
                {
                    func: (e) => paste(e, false),
                    desc: "Content",
                    title: "Pastes a copy of the paragraphs, independent of the original.",
                    show: show && allowPasteContent,
                },
            ];
            const first = entries.find((f) => f.show);
            if (first) {
                first.heading = heading;
            }
            return entries;
        };
        return [
            ...choices,
            ...group("Above, as", isStart || isOutside, (e, asRef) =>
                this.pasteAbove(e, par, asRef, asRef ? style : "id")
            ),
            ...group("Below, as", isEnd || isOutside, (e, asRef) =>
                this.pasteBelow(e, par, asRef, asRef ? style : "id")
            ),
            {
                func: () => {},
                desc: "Cancel",
                show: true,
                // Apart from the paste entries.
                spacingBefore: 12,
            },
        ];
    }

    getMoveFunctions(par: ParContext): MenuFunctionList {
        return [
            {
                func: (e) => this.moveAbove(e, par),
                desc: "Above",
                show: this.viewctrl.clipMeta.allowPasteContent,
            },
            {
                func: (e) => this.moveBelow(e, par),
                desc: "Below",
                show: this.viewctrl.clipMeta.allowPasteContent,
            },
            {func: empty, desc: "Cancel", show: true},
        ];
    }

    async cutPar(e: MouseEvent, par: ParContext) {
        if (par.isDeletableOnItsOwn() && !(await confirmCut(false))) {
            return;
        }
        if (!par.isDeletableOnItsOwn()) {
            showMessageDialog(
                "Can't delete this paragraph on its own. " +
                    "It's either the beginning or end of an area, " +
                    "or it's inside an area reference."
            );
            return;
        }
        const sel = getMinimalUnbrokenSelection(par, par);
        if (sel.hasMultiple()) {
            showMessageDialog(
                "Error cutting par: Unbroken selection shouldn't have had multiple pars."
            );
            return;
        }
        const docParId = [this.viewctrl.docId, par.originalPar.id];

        const r = await to(
            $http.post<IClipBoardResponse>(
                "/clipboard/cut/" +
                    docParId[0] +
                    "/" +
                    docParId[1] +
                    "/" +
                    docParId[1],
                {}
            )
        );
        if (!r.ok) {
            await showMessageDialog(r.result.data.error);
            return;
        }
        const pars = r.result.data.pars;
        if (pars.length > 0) {
            this.viewctrl.editingHandler.handleDelete({
                pars: sel,
                type: EditType.Edit,
            });
        }
    }

    async copyPar(e: MouseEvent, par: ParContext) {
        const docParId = [par.par.docId, par.par.id];
        const r = await to(
            $http.post(
                "/clipboard/copy/" +
                    docParId[0] +
                    "/" +
                    docParId[1] +
                    "/" +
                    docParId[1],
                {}
            )
        );
        if (!r.ok) {
            await showMessageDialog(r.result.data.error);
            return;
        }
    }

    async copyOrCutArea(e: MouseEvent, unb: UnbrokenSelection, cut: boolean) {
        const areaStart = unb.start.originalPar.id;
        const areaEnd = unb.end.originalPar.id;
        const docId = this.viewctrl.docId;

        if (cut && !(await confirmCut(unb.hasMultiple()))) {
            return;
        }
        if (cut) {
            const r = await to(
                $http.post<IClipBoardResponse>(
                    `/clipboard/cut/${docId}/${areaStart}/${areaEnd}`,
                    {}
                )
            );
            if (!r.ok) {
                await showMessageDialog(r.result.data.error);
                return;
            }

            this.viewctrl.editingHandler.handleDelete({
                pars: unb,
                type: EditType.Edit,
            });
            this.viewctrl.editingHandler.setSelection(undefined);
        } else {
            let areaName = null;
            if (
                unb.start.par.parent instanceof Area &&
                unb.end.par.parent instanceof Area &&
                unb.start.par.parent.equals(unb.end.par.parent)
            ) {
                areaName = unb.start.par.parent.areaname;
            }
            const r = await to(
                $http.post(`/clipboard/copy/${docId}/${areaStart}/${areaEnd}`, {
                    area_name: areaName,
                })
            );
            if (!r.ok) {
                await showMessageDialog(r.result.data.error);
                return;
            }
            this.viewctrl.editingHandler.setSelection(undefined);
        }
    }

    cutSelection(e: MouseEvent, parOrArea: UnbrokenSelection) {
        this.copyOrCutArea(e, parOrArea, true);
    }

    copySelection(e: MouseEvent, parOrArea: UnbrokenSelection) {
        this.copyOrCutArea(e, parOrArea, false);
    }
}
