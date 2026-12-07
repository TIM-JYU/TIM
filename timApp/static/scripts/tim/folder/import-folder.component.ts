import {Component} from "@angular/core";
import {HttpClient} from "@angular/common/http";
import {itemglobals} from "tim/util/globals";
import {toPromise} from "tim/util/utils";
import type {AngularError} from "tim/util/utils";
import {showMessageDialog} from "tim/ui/showMessageDialog";

interface ImportResult {
    created_documents: string[];
    updated_documents: string[];
    unchanged_documents: string[];
    created_folders: string[];
    skipped: {path: string; reason: string; url?: string}[];
    marked: string[];
    partial: {path: string; reason: string; url: string}[];
    rights_issues: {path: string; reason: string}[];
    source_owners: {path: string; owners: string[]}[];
}

@Component({
    selector: "tim-import-folder",
    template: `
        <tim-alert severity="warning" i18n>
            ZIP import does not merge changes. Importing can overwrite changes
            to existing paragraphs without warning. Use this only for one-way
            transfers, not simultaneous editing.
        </tim-alert>
        <details class="import-instructions">
            <summary i18n>Instructions and limitations</summary>
            <ol>
                <li i18n>Choose one TIM instance as the source for editing.
                    Before editing on another instance, import the latest ZIP
                    there and stop editing on the previous source.</li>
                <li i18n>Create a fresh ZIP after editing and import it into the
                    destination folder. Do not edit the destination documents
                    while newer versions may still be imported there.</li>
                <li i18n>Check the import result and resolve skipped items before
                    treating the destination as up to date. Keep a backup before
                    importing over existing documents.</li>
                <li i18n>After every import, if you intend to edit and import the
                    files again, first resolve any conflicts and missing-block
                    TODOs in the destination TIM. Then export a fresh ZIP from
                    that TIM and use its files as the new editing base instead
                    of the old files. This is especially important when blocks
                    were added or deleted: new blocks receive IDs during import,
                    and missing blocks may have been retained.</li>
            </ol>
            <ul>
                <li i18n>For an older ZIP document, only new blocks with IDs are
                    imported; existing blocks and settings are not changed.
                    Timestamps alone cannot reliably detect conflicting edits.</li>
                <li i18n>Documents and folders missing from the ZIP are not deleted
                    from the destination.</li>
                <li i18n>By default, paragraphs missing from the ZIP are retained
                    and marked with a TODO. Selecting the delete option removes
                    them instead, except for settings paragraphs, which are kept.</li>
                <li i18n>Existing documents require edit access; creating a document
                    or folder requires edit access to its parent folder. Other
                    access checks may also prevent import.</li>
                <li i18n>Existing rights are preserved. For new items, rights are
                    restored for groups found by name; the importer remains an owner.
                    Check group names carefully when importing from another TIM.</li>
                <li i18n>Aliases and references to other documents are not remapped.
                    Uploaded files and document history are not transferred.</li>
                <li i18n>Only UTF-8 text files can be imported as documents.
                    Folder and document names must be valid TIM paths.</li>
            </ul>
        </details>
        <p i18n>Select or drop a ZIP file to import into this folder.</p>
        <p i18n>Items are imported individually; an error may leave earlier items imported.</p>
        <div class="well" (dragover)="dragOver($event)" (drop)="drop($event, zipInput)">
            <input #zipInput hidden type="file" accept=".zip,application/zip"
                   (change)="selectFile($event)">
            <button type="button" class="timButton" [disabled]="importing"
                    (click)="zipInput.click()" i18n>Choose ZIP file</button>
            <span *ngIf="file; else noFile"> {{ file.name }}</span>
            <ng-template #noFile><span i18n> No file selected</span></ng-template>
            <p i18n>Or drop a ZIP file here.</p>
        </div>
        <label style="margin-right: 1em;">
            <input type="checkbox" style="margin-right: 0.5em;"
                   [(ngModel)]="deleteMissing" [disabled]="importing">
            <ng-container i18n>Delete paragraphs missing from the ZIP</ng-container>
        </label>
        <button type="button" class="timButton" [disabled]="!file || importing"
                (click)="upload()" i18n>Import ZIP</button>
        <span *ngIf="importing" i18n>Importing...</span>
        <div *ngIf="result">
            <p i18n>Documents created: {{ result.created_documents.length }};
                updated: {{ result.updated_documents.length }};
                unchanged: {{ result.unchanged_documents.length }}.
                Folders created: {{ result.created_folders.length }}.</p>
            <details>
                <summary i18n>Processed items</summary>
                <p *ngIf="result.created_documents.length" i18n>Created documents:</p>
                <ul><li *ngFor="let path of result.created_documents">
                    <a [href]="documentUrl(path)" target="_blank" rel="noopener">{{ path }}</a>
                </li></ul>
                <p *ngIf="result.updated_documents.length" i18n>Updated documents:</p>
                <ul><li *ngFor="let path of result.updated_documents">
                    <a [href]="documentUrl(path)" target="_blank" rel="noopener">{{ path }}</a>
                </li></ul>
                <p *ngIf="result.unchanged_documents.length" i18n>Unchanged documents:</p>
                <ul><li *ngFor="let path of result.unchanged_documents">
                    <a [href]="documentUrl(path)" target="_blank" rel="noopener">{{ path }}</a>
                </li></ul>
                <p *ngIf="result.created_folders.length" i18n>Created folders:</p>
                <ul><li *ngFor="let path of result.created_folders">{{ path }}</li></ul>
            </details>
            <div *ngIf="result.partial.length">
                <p i18n>Partially imported documents:</p>
                <ul><li *ngFor="let item of result.partial">
                    <a [href]="item.url" target="_blank" rel="noopener">{{ item.path }}</a>: {{ item.reason }}
                </li></ul>
            </div>
            <div *ngIf="result.rights_issues.length">
                <p i18n>Rights not restored:</p>
                <ul><li *ngFor="let item of result.rights_issues">{{ item.path }}: {{ item.reason }}</li></ul>
            </div>
            <div *ngIf="result.marked.length">
                <p i18n>Documents containing ZIP missing-block TODOs:</p>
                <ul><li *ngFor="let path of result.marked">
                    <a [href]="documentUrl(path)" target="_blank" rel="noopener">{{ path }}</a>
                </li></ul>
            </div>
            <div *ngIf="result.skipped.length">
                <p i18n>Skipped items:</p>
                <ul><li *ngFor="let item of result.skipped">
                    <a *ngIf="item.url; else plainPath" [href]="item.url"
                       target="_blank" rel="noopener">{{ item.path }}</a>
                    <ng-template #plainPath>{{ item.path }}</ng-template>: {{ item.reason }}
                </li></ul>
            </div>
            <details *ngIf="result.source_owners.length">
                <summary i18n>Owners in ZIP metadata</summary>
                <ul><li *ngFor="let item of result.source_owners">
                    {{ item.path || "." }}: {{ item.owners.join(", ") }}
                </li></ul>
            </details>
        </div>
    `,
    styles: [
        `
        .import-instructions > summary {
            cursor: pointer;
            list-style: none;
        }
        .import-instructions > summary::-webkit-details-marker {
            display: none;
        }
        .import-instructions > summary::before {
            content: "+";
            display: inline-block;
            width: 1.2em;
            font-size: 1.3em;
            font-weight: bold;
        }
        .import-instructions[open] > summary::before {
            content: "-";
        }
    `,
    ],
})
export class ImportFolderComponent {
    file?: File;
    importing = false;
    deleteMissing = false;
    result?: ImportResult;

    constructor(private http: HttpClient) {}

    selectFile(event: Event) {
        const input = event.target as HTMLInputElement;
        this.file = input.files?.[0];
        input.value = "";
        this.result = undefined;
    }

    dragOver(event: DragEvent) {
        event.preventDefault();
    }

    drop(event: DragEvent, input: HTMLInputElement) {
        event.preventDefault();
        if (this.importing) {
            return;
        }
        input.value = "";
        this.file = event.dataTransfer?.files[0];
        this.result = undefined;
    }

    documentUrl(path: string) {
        return `/view/${[itemglobals().curr_item.path, path]
            .flatMap((part) => part.split("/"))
            .map(encodeURIComponent)
            .join("/")}`;
    }

    async upload() {
        if (!this.file || this.importing) {
            return;
        }
        this.importing = true;
        this.result = undefined;
        const data = new FormData();
        data.append("file", this.file);
        data.append("delete_missing", String(this.deleteMissing));
        const response = await toPromise<ImportResult, AngularError>(
            this.http.post<ImportResult>(
                `/unzip/${itemglobals().curr_item.id}`,
                data
            )
        );
        this.importing = false;
        if (!response.ok) {
            await showMessageDialog(response.result.error.error);
            return;
        }
        this.result = response.result;
    }
}
