import $ from "jquery";
import {AngularDialogComponent} from "tim/ui/angulardialog/angular-dialog-component.directive";
import {
    Component,
    ElementRef,
    HostListener,
    NgModule,
    NgZone,
} from "@angular/core";
import {watchEditMode} from "tim/document/editing/editmode";
import {DialogModule} from "tim/ui/angulardialog/dialog.module";
import {TimUtilityModule} from "tim/ui/tim-utility.module";
import {HttpClient, HttpClientModule} from "@angular/common/http";
import {$rootScope} from "tim/util/ngimport";
import {PurifyModule} from "tim/util/purify.module";
import type {HelpPar} from "tim/document/structure/helpPar";
import type {ParContext} from "tim/document/structure/parContext";
import {documentglobals} from "tim/util/globals";
import {copyToClipboard, toPromise} from "tim/util/utils";
import type {ViewCtrl} from "tim/document/viewctrl";
import type {
    IMenuFunctionEntry,
    MenuFunctionList,
} from "tim/document/viewutils";
import {CommonModule} from "@angular/common";
import ClickEvent = JQuery.ClickEvent;
import TriggeredEvent = JQuery.TriggeredEvent;

export type EditMode = "par" | "area";

export interface IPopupParams {
    actions: MenuFunctionList;
    contenturl?: string;
    editbutton: boolean;
    editcontext?: EditMode;
    save: boolean;
    srcid: ParContext | HelpPar;
    vctrl: ViewCtrl;
}

enum RefStyle {
    Local,
    Remote,
    TaskId,
}

/**
 * A popup menu component that is used in the document view.
 */
@Component({
    selector: "tim-popup-menu-dialog",
    template: `
        <tim-dialog-frame size="xs"
                          [minimizable]="false"
                          [mightBeAsync]="false"
                          anchor="absolute">
            <ng-container body>
                <div class="flex cl">
                    <div class="error" *ngIf="vctrl.notification" [innerText]="vctrl.notification"></div>
                    <div class="paragraphs pastePreview" *ngIf="content" [innerHtml]="content | purify"></div>

                    <ng-container *ngFor="let f of actions">
                    <div *ngIf="f.heading" class="menu-heading">{{ f.heading }}</div>
                    <label *ngIf="f.choice as choice" class="menu-choice"
                           [title]="f.title ?? ''"
                           [style.margin-top.px]="f.spacingBefore">
                        <input type="radio" [name]="choice.group"
                               [checked]="choice.checked"
                               (change)="pick(f)">
                        {{ f.desc }}
                    </label>
                    <div *ngIf="!f.choice" class="flex rw align-center"
                         [style.margin-top.px]="f.spacingBefore">
                        <button class="timButton btn-sm flex-grow-5"
                                focusMe
                                [enable]="f === firstButton"
                                [innerText]="f.desc"
                                [title]="f.title ?? ''"
                                (click)="callFunc($event, f)">
                        </button>

                        <input *ngIf="(save && (f.allowAsDefault === undefined || f.allowAsDefault)); else emptyMargin"
                               [checked]="getChecked(f.desc)"
                               (click)="clicked(f)"
                               tabindex="-1"
                               style="margin: 5px 0 5px 15px;"
                               title="{{ getInputTitle(f) }}"
                               type="radio">
                        <ng-template #emptyMargin>
                            <input type="radio" disabled style="margin: 5px 0 5px 15px; visibility: hidden">
                        </ng-template>
                    </div>
                    </ng-container>

                    <div class="flex rw btn-group"
                         style="padding-top: 10px; margin-right: 28px"
                         *ngIf="editbutton && editable">
                        <button class="timButton parEditButton flex-grow-5"
                                (click)="parModeClicked()"
                                [class.btn-toggled]="editState === 'par'"
                                title="Toggle advanced edit mode">
                            <i class="glyphicon glyphicon-minus"></i>
                            <i class="glyphicon glyphicon-pencil"></i>
                        </button>
                    </div>
                </div>
            </ng-container>
        </tim-dialog-frame>
    `,
    styles: [
        `
            .menu-heading {
                font-weight: bold;
                margin: 4px 0 2px;
            }

            .menu-choice {
                display: block;
                margin: 0 0 2px 0.5em;
                font-weight: normal;
            }
        `,
    ],
})
export class PopupMenuDialogComponent extends AngularDialogComponent<
    IPopupParams,
    void
> {
    protected dialogName = "popupMenu";
    public editState: EditMode | null = documentglobals().editMode;
    content?: string;
    private labelClickHandlerSet = false;
    private olds: Partial<IPopupParams> & {editState?: EditMode | null} = {
        contenturl: undefined,
        editState: undefined,
    };
    private p!: IPopupParams;

    constructor(
        private http: HttpClient,
        private zone: NgZone,
        private el: ElementRef<HTMLElement>
    ) {
        super();
    }

    /**
     * Moves the focus between the entries with the arrows, Home and End,
     * so that the menu works without a mouse. In a group of radio buttons
     * the arrows choose as usual.
     */
    @HostListener("keydown", ["$event"])
    onMenuKey(ev: KeyboardEvent) {
        if (ev.ctrlKey || ev.metaKey || ev.altKey || ev.shiftKey) {
            return;
        }
        const keys = ["ArrowDown", "ArrowUp", "Home", "End"];
        const target = ev.target;
        if (
            !keys.includes(ev.key) ||
            (target instanceof HTMLInputElement && target.type === "radio")
        ) {
            return;
        }
        const buttons = Array.from(
            this.el.nativeElement.querySelectorAll<HTMLButtonElement>(
                "button.timButton:not([disabled])"
            )
        );
        if (buttons.length === 0) {
            return;
        }
        const i = buttons.findIndex((b) => b === target);
        const n = buttons.length;
        let next: number;
        if (ev.key === "Home") {
            next = 0;
        } else if (ev.key === "End") {
            next = n - 1;
        } else if (ev.key === "ArrowDown") {
            next = i < 0 ? 0 : (i + 1) % n;
        } else {
            next = i < 0 ? n - 1 : (i - 1 + n) % n;
        }
        ev.preventDefault();
        buttons[next].focus();
    }

    updateAttrs(p: Partial<IPopupParams>) {
        this.p = {...this.p, ...p};
        this.zone.run(() => {});
    }

    get editable() {
        return this.vctrl.item.rights.editable;
    }

    get vctrl() {
        return this.p.vctrl;
    }

    get editbutton() {
        return this.p.editbutton;
    }

    /** The first entry that is a button, which gets the focus. */
    get firstButton() {
        return this.actions.find((a) => !a.choice);
    }

    /** Pick a radio button entry: the menu stays open. */
    pick(f: IMenuFunctionEntry) {
        for (const a of this.p.actions) {
            if (a.choice && a.choice.group === f.choice?.group) {
                a.choice.checked = a === f;
            }
        }
        void f.func(new MouseEvent("click"));
    }

    get actions() {
        return this.p.actions.filter((a) => a.show);
    }

    get save() {
        return this.p.save;
    }

    ngOnInit() {
        this.p = this.data;
    }

    // Places the menu in view once its size has settled: until then it is
    // not shown, so that it does not move under a finger that aims at it.
    private fitObserver?: ResizeObserver;
    private fitTimer?: number;
    private static readonly SETTLE_MS = 150;
    private static readonly MAX_HIDDEN_MS = 1000;
    private static readonly FIT_MARGIN = 4;

    ngAfterViewInit() {
        super.ngAfterViewInit();
        const el = this.frame.dragelem.nativeElement;
        // Not hidden by visibility: the first entry gets the focus.
        el.style.opacity = "0";
        const show = () => {
            this.fitObserver?.disconnect();
            this.fitObserver = undefined;
            window.clearTimeout(this.fitTimer);
            window.clearTimeout(maxTimer);
            this.fitInView(el);
            el.style.opacity = "";
        };
        this.fitObserver = new ResizeObserver(() => {
            window.clearTimeout(this.fitTimer);
            this.fitTimer = window.setTimeout(
                show,
                PopupMenuDialogComponent.SETTLE_MS
            );
        });
        this.fitObserver.observe(el);
        const maxTimer = window.setTimeout(
            show,
            PopupMenuDialogComponent.MAX_HIDDEN_MS
        );
    }

    ngOnDestroy() {
        this.fitObserver?.disconnect();
        window.clearTimeout(this.fitTimer);
        super.ngOnDestroy();
    }

    /**
     * Moves the menu up or left if a part of it would be outside the view,
     * as the menu of a block near the bottom of the view. On a phone the
     * visible part of a zoomed page is that of the visual viewport.
     */
    private fitInView(el: HTMLElement) {
        const m = PopupMenuDialogComponent.FIT_MARGIN;
        const r = el.getBoundingClientRect();
        const vv = window.visualViewport;
        const top = vv?.offsetTop ?? 0;
        const left = vv?.offsetLeft ?? 0;
        const bottom = top + (vv?.height ?? window.innerHeight);
        const right = left + (vv?.width ?? window.innerWidth);
        const dy = Math.min(r.bottom - (bottom - m), r.top - (top + m));
        const dx = Math.min(r.right - (right - m), r.left - (left + m));
        if (dy <= 0 && dx <= 0) {
            return;
        }
        const pos = this.frame.getPos();
        this.frame.setPos({
            x: pos.x - Math.max(dx, 0),
            y: pos.y - Math.max(dy, 0),
        });
    }

    ngDoCheck() {
        if (this.p.contenturl != this.olds.contenturl && this.p.contenturl) {
            this.olds.contenturl = this.p.contenturl;
            this.getContent(this.p.contenturl);
        }
        if (this.editState != this.olds.editState) {
            this.olds.editState = this.editState;
            watchEditMode(this.editState);
        }
    }

    callFunc(e: MouseEvent, f: IMenuFunctionEntry) {
        /*
         runOutsideAngular is needed here.
         Otherwise, for example, the following sequence of actions will fail:

          * Click edit bar
          * Click "Add paragraph above"
          * Add a plugin (e.g. csPlugin)
          * Save
          * Run plugin

         The last step (run plugin) would fail to update plugin UI.
        */
        this.zone.runOutsideAngular(() => {
            f.func(e);
        });

        if (f.closeAfter || f.closeAfter == null) {
            this.close();
        }
    }

    getChecked(fDesc: string) {
        const stored = this.vctrl.defaultActionStorage.get();
        if (fDesc == null || stored == null) {
            return "";
        }

        return fDesc === stored ? "checked" : "";
    }

    getInputTitle(f: IMenuFunctionEntry) {
        return `Set "${f.desc}" as the default action for double-click`;
    }

    clicked(f: IMenuFunctionEntry) {
        if (!this.p.save) {
            return;
        }
        if (this.vctrl.defaultAction === f.desc) {
            this.vctrl.defaultAction = undefined;
            this.vctrl.defaultActionStorage.set(null);
        } else {
            this.vctrl.defaultAction = f.desc;
            this.vctrl.defaultActionStorage.set(f.desc);
        }
    }

    async getContent(contentUrl: string) {
        if (!contentUrl) {
            this.content = undefined;
            return;
        }

        const r = await toPromise(
            this.http.get<{texts: string}>(contentUrl, {
                params: {doc_id: this.vctrl.item.id.toString()},
            })
        );
        if (r.ok) {
            this.content = r.result.texts;
        }
    }

    parModeClicked() {
        if (this.editState === "par") {
            this.editState = null;
        } else {
            this.editState = "par";
            if (!this.labelClickHandlerSet) {
                $("div.paragraphs")
                    .on("click", ".cnt-labels", (e) => {
                        this.copyReference(e);
                    })
                    .on("click", ".header-name", (e) => {
                        this.copyReference(e);
                    });
                this.labelClickHandlerSet = true;
            }
        }
        $rootScope.$evalAsync();
    }

    doCopyReference(text: string, style: RefStyle): string {
        const texts = text.split("=");
        if (texts.length > 1) {
            text = texts[1];
        }
        let remotePrefix = "";
        if (style == RefStyle.Remote) {
            let rrn = "";
            const ac = this.data.vctrl.docSettings.autocounters;
            if (ac) {
                rrn = ac.remoteRefName;
            }
            if (!rrn) {
                rrn = this.data.vctrl.reviewCtrl.item.name;
            }
            remotePrefix = rrn + ".";
        } else if (style == RefStyle.TaskId) {
            return `${this.data.vctrl.item.id}.${text}`;
        }
        return `%%"${remotePrefix}${text}"|ref%%`;
    }

    copyRemoteReference(
        e: TriggeredEvent<HTMLElement, undefined, unknown, HTMLElement>
    ) {
        this.doCopyReference(e.target.innerText, RefStyle.Remote);
    }

    copyReference(e: ClickEvent<HTMLElement, undefined, unknown, HTMLElement>) {
        let style = RefStyle.Local;
        if (e.ctrlKey) {
            style = RefStyle.Remote;
        } else if (e.altKey) {
            style = RefStyle.TaskId;
        }
        const s = this.doCopyReference(e.target.innerText, style);
        try {
            copyToClipboard(s);
        } catch (ex) {
            alert(ex);
        }
    }

    getCtx() {
        return this.p.srcid;
    }
}

@NgModule({
    declarations: [PopupMenuDialogComponent],
    imports: [
        CommonModule,
        DialogModule,
        TimUtilityModule,
        HttpClientModule,
        PurifyModule,
    ],
})
export class PopupMenuDialogModule {}
