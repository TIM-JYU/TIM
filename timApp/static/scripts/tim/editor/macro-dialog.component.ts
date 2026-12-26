import {CommonModule} from "@angular/common";
import {Component, NgModule} from "@angular/core";
import type {IEditorState} from "tim/editor/editorState";
import {AngularDialogComponent} from "tim/ui/angulardialog/angular-dialog-component.directive";
import {DialogModule} from "tim/ui/angulardialog/dialog.module";
import {TimUtilityModule} from "tim/ui/tim-utility.module";

export interface IMacroSource {
    doc_id: number;
    par_id: string;
    // The setting that has the macro, as macros or globalmacros.ADDFOREVERY.
    kind: string;
    effective: boolean;
    can_edit: boolean;
    // null if the user may not know the document.
    path: string | null;
    url: string | null;
    line: number | null;
}

export interface IMacroUse {
    name: string;
    status: "value" | "function" | "undefined" | "error";
    value: string | null;
    local: boolean;
    builtin: boolean;
    sources: IMacroSource[];
}

export interface IMacroQueryResult {
    text: string;
    value: string | null;
    error: string | null;
    macros: IMacroUse[];
}

export interface IMacroDialogParams {
    // The editor when the macros were asked for.
    state: IEditorState;
    result: IMacroQueryResult;
}

const LONG_VALUE = 200;

/**
 * Shows the value of a text of the editor and where its macros are defined.
 */
@Component({
    selector: "tim-macro-dialog",
    template: `
        <tim-dialog-frame>
            <ng-container header i18n="@@findMacro">Find macro</ng-container>
            <ng-container body>
                <ng-template #valueTemplate let-value>
                    <details *ngIf="isLong(value); else shortValue">
                        <summary><code>{{ value.substring(0, 80) }}…</code></summary>
                        <pre>{{ value }}</pre>
                    </details>
                    <ng-template #shortValue><code class="value">{{ value }}</code></ng-template>
                </ng-template>

                <p *ngIf="!query.text" i18n="@@macroNone">Select a macro or a text that has macros, or place the cursor on a macro.</p>
                <div *ngIf="query.value != null" class="whole">
                    <code class="value">{{ query.text }}</code> =
                    <ng-container *ngTemplateOutlet="valueTemplate; context: {$implicit: query.value}"></ng-container>
                </div>
                <tim-alert *ngIf="query.error" severity="warning">{{ query.error }}</tim-alert>

                <section *ngFor="let m of query.macros">
                    <strong>{{ m.name }}</strong>
                    <ng-container [ngSwitch]="m.status">
                        <ng-container *ngSwitchCase="'value'">
                            = <ng-container *ngTemplateOutlet="valueTemplate; context: {$implicit: m.value}"></ng-container>
                        </ng-container>
                        <em *ngSwitchCase="'function'">&ngsp;(<ng-container i18n="@@macroFunction">function</ng-container>)</em>
                        <span *ngSwitchCase="'error'" class="text-danger">&ngsp;{{ m.value }}</span>
                        <ng-container *ngSwitchCase="'undefined'">
                            <em *ngIf="!m.local && !m.builtin && !m.sources.length">&ngsp;(<ng-container i18n="@@macroNotFound">not found</ng-container>)</em>
                        </ng-container>
                    </ng-container>
                    <ul>
                        <li *ngIf="m.local" i18n="@@macroLocal">Defined in this block</li>
                        <li *ngIf="m.builtin" i18n="@@macroBuiltin">Defined by TIM</li>
                        <li *ngFor="let s of m.sources" [class.text-muted]="!s.effective">
                            <a *ngIf="s.url; else hidden" [href]="s.url" [title]="s.path" target="_blank">
                                <ng-container *ngIf="s.doc_id === data.state.docId; else path" i18n="@@macroThisDocument">This document</ng-container>
                                <ng-template #path>{{ s.path }}</ng-template>
                            </a>
                            <ng-template #hidden><em i18n="@@macroHiddenDocument">A document that you cannot view</em></ng-template>
                            <ng-container *ngIf="s.line">, <ng-container i18n="@@macroLine">line</ng-container> {{ s.line }}</ng-container>
                            <small>&ngsp;{{ s.kind }}</small>
                            <a *ngIf="canEdit(s)" class="edit" [href]="editUrl(s)" target="_blank"
                               title="Edit the definition" i18n-title="@@macroEdit"><i class="glyphicon glyphicon-pencil"></i></a>
                            <em *ngIf="!s.effective">&ngsp;(<ng-container i18n="@@macroOverridden">overridden</ng-container>)</em>
                        </li>
                    </ul>
                </section>
                <small *ngIf="query.macros.length" class="text-muted" i18n="@@macroSavedSettings">The values are calculated for you with the saved settings.</small>
            </ng-container>
        </tim-dialog-frame>
    `,
    styles: [
        `
            .value, pre {
                white-space: pre-wrap;
                overflow-wrap: anywhere;
            }
            details {
                display: inline-block;
                vertical-align: top;
                max-width: 100%;
            }
            pre {
                max-height: 20em;
                overflow: auto;
            }
            .whole {
                margin-bottom: 1em;
            }
            .edit {
                margin-left: 0.5em;
            }
            ul {
                padding-left: 1.5em;
            }
            li {
                overflow-wrap: anywhere;
            }
        `,
    ],
})
export class MacroDialogComponent extends AngularDialogComponent<
    IMacroDialogParams,
    void
> {
    protected dialogName = "findMacro";

    get query() {
        return this.data.result;
    }

    dismiss() {
        this.close();
    }

    /**
     * Tells whether the source can be opened in another editor. The blocks
     * that are open in this one cannot, as the changes would conflict.
     */
    canEdit(s: IMacroSource) {
        const state = this.data.state;
        const isOpen =
            s.doc_id === state.docId &&
            (s.par_id === state.parId ||
                state.text.includes(`id="${s.par_id}"`));
        return s.can_edit && s.url != null && !isOpen;
    }

    editUrl(s: IMacroSource) {
        const line = s.line ? `&editline=${s.line}` : "";
        return s.url!.replace("#", `?editpar=${s.par_id}${line}#`);
    }

    isLong(value: string) {
        return value.length > LONG_VALUE || value.split("\n").length > 4;
    }
}

@NgModule({
    declarations: [MacroDialogComponent],
    imports: [CommonModule, DialogModule, TimUtilityModule],
})
export class MacroDialogModule {}
