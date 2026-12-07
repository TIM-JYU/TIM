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

interface RemoteConnection {
    url: string;
    folder: string;
    username: string;
    keyPrefix: string;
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
        <hr>
        <h4 i18n="@@zipTransferConnectionTitle">Remote TIM transfer</h4>
        <p i18n="@@zipPushExistingFolder">The destination folder must already exist. Push uses ZIP import and can overwrite changes; check the result and keep a backup.</p>
        <p i18n="@@zipPullWarning">Pull imports the remote folder into this folder. It can overwrite changes here; check the result and keep a backup.</p>
        <p i18n="@@zipPushStorageHelp">Saving stores the address, folder, username, and API key in this browser for this user and source folder. The PIN is not saved. The key is accessible to scripts on this TIM site and to other users of this browser profile.</p>
        <p i18n="@@remoteConnectionClearHelp">To remove the saved connection, empty all fields and save.</p>
        <div>
            <div class="form-group">
                <label for="remote-tim-url" i18n>Remote TIM address</label>
                <span id="remote-tim-url-help" i18n="@@zipPushAddressHelp"> — Server address including https://, without a document path; trailing slash optional.</span>
                <input id="remote-tim-url" type="url" class="form-control"
                       autocomplete="off" [(ngModel)]="remote.url"
                       placeholder="https://example.tim.education"
                       aria-describedby="remote-tim-url-help">
            </div>
            <p *ngIf="remote.url.trim().toLowerCase().startsWith('http://')" role="alert" i18n="@@zipPushHttpWarning">HTTP is unencrypted: the key, PIN and ZIP may be visible on the network.</p>
            <div class="form-group">
                <label for="remote-tim-folder" i18n>Remote folder path</label>
                <span id="remote-tim-folder-help" i18n> — TIM folder path without
                    /manage/ or /view/ and without leading or trailing slashes.</span>
                <input id="remote-tim-folder" type="text" class="form-control"
                       autocomplete="off" [(ngModel)]="remote.folder"
                       placeholder="users/username/folder"
                       aria-describedby="remote-tim-folder-help">
            </div>
            <div class="form-group">
                <label for="remote-tim-user" i18n>Remote TIM username</label>
                <input id="remote-tim-user" type="text" class="form-control"
                       autocomplete="off" [(ngModel)]="remote.username">
            </div>
            <div class="form-group">
                <label for="remote-tim-prefix" i18n="@@zipPushKey">API key</label>
                <input id="remote-tim-prefix" type="text" class="form-control"
                       autocomplete="off" [(ngModel)]="remote.keyPrefix">
            </div>
            <div class="form-group">
                <label for="remote-tim-pin" i18n="@@zipPushPin">PIN (not saved)</label>
                <input id="remote-tim-pin" type="password" class="form-control"
                       autocomplete="new-password" [(ngModel)]="remotePin">
            </div>
            <button type="button" class="timButton" (click)="saveRemote()" i18n>Save connection</button>
            <button type="button" class="timButton" (click)="transferRemote('push')"
                    [disabled]="pushing || !remote.url.trim() || !remote.folder.trim() || !remote.username.trim() || !remote.keyPrefix.trim() || !remotePin"
                    i18n="@@zipPushButton">Push to remote TIM</button>
            <button type="button" class="timButton" (click)="transferRemote('pull')"
                    [disabled]="pushing || !remote.url.trim() || !remote.folder.trim() || !remote.username.trim() || !remote.keyPrefix.trim() || !remotePin"
                    i18n="@@zipPullButton">Pull from remote TIM</button>
            <span *ngIf="pushing" i18n="@@zipTransferWorking">Transferring...</span>
            <p *ngIf="remoteSaved" role="status" i18n>
                Connection saved in this browser; the PIN was not saved.
            </p>
            <p *ngIf="remoteCleared" role="status" i18n>
                Connection removed from this browser.
            </p>
            <p *ngIf="remoteStorageError" role="alert" i18n>
                Could not access the saved connection in this browser.
            </p>
            <div *ngIf="pushResult as r">
                <p i18n="@@zipPushResult">Documents created: {{r.created_documents.length}}; updated: {{r.updated_documents.length}}; unchanged: {{r.unchanged_documents.length}}. Folders created: {{r.created_folders.length}}.</p>
                <p *ngIf="r.skipped.length || r.partial.length || r.marked.length || r.rights_issues.length" i18n="@@zipTransferIssues">Review these import warnings in the destination folder:</p>
                <ul>
                    <li *ngFor="let item of r.skipped">{{item.path}}: {{item.reason}}</li>
                    <li *ngFor="let item of r.partial">{{item.path}}: {{item.reason}}</li>
                    <li *ngFor="let path of r.marked">{{path}}: <span i18n="@@zipPushMissingBlocks">missing-block TODO</span></li>
                    <li *ngFor="let item of r.rights_issues">{{item.path}}: {{item.reason}}</li>
                </ul>
            </div>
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
    remote: RemoteConnection = {
        url: "",
        folder: "",
        username: "",
        keyPrefix: "",
    };
    remotePin = "";
    remoteSaved = false;
    remoteCleared = false;
    remoteStorageError = false;
    pushing = false;
    pushResult?: ImportResult;

    private readonly remoteStorageKey = `tim.remote-connection.${
        itemglobals().current_user.id
    }.${itemglobals().curr_item.id}`;

    constructor(private http: HttpClient) {
        try {
            const stored = localStorage.getItem(this.remoteStorageKey);
            if (stored) {
                const value: unknown = JSON.parse(stored);
                if (typeof value !== "object" || value === null) {
                    throw new Error("Invalid saved connection");
                }
                const fields = value as Record<string, unknown>;
                if (
                    typeof fields.url !== "string" ||
                    typeof fields.folder !== "string" ||
                    typeof fields.username !== "string" ||
                    typeof fields.keyPrefix !== "string"
                ) {
                    throw new Error("Invalid saved connection");
                }
                this.remote = {
                    url: fields.url,
                    folder: fields.folder,
                    username: fields.username,
                    keyPrefix: fields.keyPrefix,
                };
            } else {
                this.remote.username = itemglobals().current_user.name;
            }
        } catch {
            this.remoteStorageError = true;
        }
    }

    saveRemote() {
        this.remoteSaved = false;
        this.remoteCleared = false;
        this.remoteStorageError = false;
        try {
            const {url, folder, username, keyPrefix} = this.remote;
            if ([url, folder, username, keyPrefix].every((v) => !v.trim())) {
                localStorage.removeItem(this.remoteStorageKey);
                this.remotePin = "";
                this.remoteCleared = true;
            } else {
                localStorage.setItem(
                    this.remoteStorageKey,
                    JSON.stringify(this.remote)
                );
                this.remoteSaved = true;
            }
        } catch {
            this.remoteStorageError = true;
        }
    }

    async transferRemote(direction: "push" | "pull") {
        if (
            this.pushing ||
            !this.remote.url.trim() ||
            !this.remote.folder.trim() ||
            !this.remote.username.trim() ||
            !this.remote.keyPrefix.trim() ||
            !this.remotePin
        ) {
            return;
        }
        this.pushing = true;
        this.pushResult = undefined;
        const response = await toPromise<ImportResult, AngularError>(
            this.http.post<ImportResult>(
                `/manage/zip-push/${itemglobals().curr_item.id}${
                    direction === "pull" ? "/pull" : ""
                }`,
                {
                    url: this.remote.url.trim(),
                    folder: this.remote.folder.trim(),
                    username: this.remote.username.trim(),
                    key: this.remote.keyPrefix.trim(),
                    pin: this.remotePin,
                }
            )
        );
        this.pushing = false;
        if (!response.ok) {
            const error: unknown = response.result?.error;
            const detail =
                typeof error === "object" && error !== null && "error" in error
                    ? (error as {error?: unknown}).error
                    : undefined;
            const message =
                typeof detail === "string"
                    ? detail
                    : $localize`:@@zipTransferFailed:Transfer failed. Check the connection and try again.`;
            await showMessageDialog(message);
            return;
        }
        this.pushResult = response.result;
    }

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
