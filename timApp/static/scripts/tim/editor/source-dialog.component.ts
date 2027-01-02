import {CommonModule} from "@angular/common";
import {HttpClient, HttpClientModule} from "@angular/common/http";
import type {OnDestroy, OnInit} from "@angular/core";
import {Component, NgModule} from "@angular/core";
import {FormsModule} from "@angular/forms";
import * as t from "io-ts";
import type {IEditorState} from "tim/editor/editorState";
import {selectionParams} from "tim/editor/editorState";
import {AngularDialogComponent} from "tim/ui/angulardialog/angular-dialog-component.directive";
import {DialogModule} from "tim/ui/angulardialog/dialog.module";
import {TimUtilityModule} from "tim/ui/tim-utility.module";
import {TimStorage, toPromise} from "tim/util/utils";

export interface ISourceDialogParams {
    // The present state of the editor, or undefined after it is closed.
    getState: () => IEditorState | undefined;
}

interface IExpandedAttribute {
    name: string;
    source: string;
    // Null if there is an error or TIM does not expand the attribute.
    value: string | null;
    error: string | null;
}

interface IExpandedBlock {
    text: string;
    error: string | null;
    attributes: IExpandedAttribute[];
}

interface IShownBlock {
    lines: string[];
    error: string | null;
    attributes: IExpandedAttribute[];
}

// How often to look for changes in the editor, in milliseconds.
const CHECK_INTERVAL = 1000;

/**
 * Shows blocks of the editor as they are after expanding the macros, which is
 * the text that is converted to HTML.
 */
@Component({
    selector: "tim-source-dialog",
    template: `
        <tim-dialog-frame>
            <ng-container header i18n="@@expandedSource">Show source</ng-container>
            <ng-container body>
                <div class="options">
                    <button class="timButton btn-sm" (click)="update()" [disabled]="editorClosed" i18n="@@expandedSourceUpdate">Update</button>
                    <label><input type="checkbox" [(ngModel)]="auto" (ngModelChange)="saveOptions()" [disabled]="editorClosed">
                        <ng-container i18n="@@expandedSourceAuto">Update automatically</ng-container></label>
                    <label><input type="checkbox" [(ngModel)]="whitespace" (ngModelChange)="saveOptions()">
                        <ng-container i18n="@@expandedSourceWhitespace">Show white space</ng-container></label>
                </div>
                <tim-alert *ngIf="error" severity="danger">{{ error }}</tim-alert>
                <ng-container *ngFor="let b of blocks">
                    <div *ngFor="let a of b.attributes" class="attribute">
                        <code>{{ a.name }}="{{ a.source }}"</code> →
                        <strong *ngIf="a.value != null">{{ a.value }}</strong>
                        <span *ngIf="a.error" class="text-danger">{{ a.error }}</span>
                        <em *ngIf="a.value == null && !a.error" i18n="@@expandedSourceNotExpanded">TIM does not expand macros in this attribute</em>
                    </div>
                    <tim-alert *ngIf="b.error; else source" severity="warning">{{ b.error }}</tim-alert>
                    <ng-template #source>
                        <div class="source"><div class="line" *ngFor="let line of b.lines">{{ whitespace ? showWhitespace(line) : line }}</div></div>
                    </ng-template>
                </ng-container>
            </ng-container>
        </tim-dialog-frame>
    `,
    styles: [
        `
            .options {
                display: flex;
                flex-wrap: wrap;
                align-items: center;
                gap: 1em;
                margin-bottom: 0.5em;
            }
            label {
                display: inline-flex;
                align-items: center;
                gap: 0.4em;
                font-weight: normal;
                margin: 0;
            }
            .attribute {
                margin-bottom: 0.3em;
                overflow-wrap: anywhere;
            }
            .source {
                counter-reset: line;
                font-family: monospace;
                border: 1px solid;
                margin-bottom: 0.5em;
            }
            .line {
                counter-increment: line;
                position: relative;
                min-height: 1.4em;
                padding-left: 3.5em;
                white-space: pre-wrap;
                overflow-wrap: anywhere;
            }
            .line::before {
                content: counter(line);
                position: absolute;
                left: 0;
                width: 2.5em;
                text-align: right;
                opacity: 0.6;
            }
        `,
    ],
})
export class SourceDialogComponent
    extends AngularDialogComponent<ISourceDialogParams, void>
    implements OnInit, OnDestroy
{
    protected dialogName = "expandedSource";
    blocks: IShownBlock[] = [];
    error?: string;
    auto = true;
    whitespace = false;
    editorClosed = false;

    private autoStorage = new TimStorage("expandedSourceAuto", t.boolean);
    private whitespaceStorage = new TimStorage(
        "expandedSourceWhitespace",
        t.boolean
    );
    private timer?: number;
    private shown?: IEditorState;
    private requests = 0;

    constructor(private http: HttpClient) {
        super();
    }

    ngOnInit() {
        this.auto = this.autoStorage.get() ?? true;
        this.whitespace = this.whitespaceStorage.get() ?? false;
        void this.update();
        this.timer = window.setInterval(
            () => this.checkEditor(),
            CHECK_INTERVAL
        );
    }

    ngOnDestroy() {
        window.clearInterval(this.timer);
        super.ngOnDestroy();
    }

    dismiss() {
        this.close();
    }

    saveOptions() {
        this.autoStorage.set(this.auto);
        this.whitespaceStorage.set(this.whitespace);
    }

    showWhitespace(line: string) {
        return line.replace(/ /g, "·").replace(/\t/g, "→\t") + "¶";
    }

    /**
     * Updates the source if the text or the selection has changed.
     */
    private checkEditor() {
        const state = this.data.getState();
        this.editorClosed = state == null;
        if (
            this.auto &&
            state &&
            (state.text !== this.shown?.text ||
                state.selection[0] !== this.shown.selection[0] ||
                state.selection[1] !== this.shown.selection[1])
        ) {
            void this.update();
        }
    }

    async update() {
        const state = this.data.getState();
        if (!state) {
            return;
        }
        this.shown = state;
        const request = ++this.requests;
        const r = await toPromise(
            this.http.post<IExpandedBlock[]>(
                `/expandedSource/${state.docId}`,
                selectionParams(state)
            )
        );
        if (request !== this.requests) {
            // A newer request has been sent meanwhile.
            return;
        }
        if (!r.ok) {
            this.error = r.result.error.error;
            return;
        }
        this.error = undefined;
        this.blocks = r.result.map((b) => ({
            lines: b.text.split("\n"),
            error: b.error,
            attributes: b.attributes,
        }));
    }
}

@NgModule({
    declarations: [SourceDialogComponent],
    imports: [
        CommonModule,
        FormsModule,
        DialogModule,
        HttpClientModule,
        TimUtilityModule,
    ],
})
export class SourceDialogModule {}
