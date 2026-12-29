// noinspection HttpUrlsUsage

import {Component, HostListener} from "@angular/core";
import {HttpClient} from "@angular/common/http";
import {itemglobals} from "tim/util/globals";
import {toPromise} from "tim/util/utils";
import type {AngularError} from "tim/util/utils";
import {showMessageDialog} from "tim/ui/showMessageDialog";
import {showConfirm} from "tim/ui/showConfirmDialog";

interface MergeSummary {
    changed: number;
    added: number;
    deleted: number;
    moved: number;
    conflicts: number;
}

interface ImportResult {
    created_documents: string[];
    updated_documents: string[];
    unchanged_documents: string[];
    created_folders: string[];
    // Older TIM versions do not return these.
    moved_documents?: string[];
    remapped_documents?: string[];
    adopted_documents?: string[];
    restored_documents?: string[];
    // Older remote TIM versions do not return deleted and summary.
    deleted?: string[];
    not_recreated?: string[];
    // A document skipped for its structure lists the errors, and the link to
    // it where it came from, if that is another TIM.
    skipped: {
        path: string;
        reason: string;
        url?: string;
        issues?: string[];
        source_url?: string;
        // The document that uses a file left out.
        document?: string;
        // The size in bytes of a file left out for it.
        size?: number;
        // "file" for a file, "kept" for a document kept on purpose, and
        // "braked" for one that the deletion brake kept.
        kind?: string;
    }[];
    marked: string[];
    summary?: Record<string, MergeSummary>;
    partial: {path: string; reason: string; url: string}[];
    // Documents imported with the errors of their structure; older TIM
    // versions do not return this.
    structure_warnings?: {
        path: string;
        reason: string;
        url: string;
        issues: string[];
        source_url?: string;
    }[];
    rights_issues: {path: string; reason: string}[];
    // Files by their path and the document they were attached to.
    file_counts?: {all: number; attached: number};
    attached_files?: {path: string; document: string}[];
    // Files that a document refers to but that are not in this TIM.
    missing_files?: {path: string; document: string; reason?: string}[];
    source_owners: {path: string; owners: string[]}[];
    // Set by sync and force transfers between TIM instances.
    sync_state_saved?: boolean;
}

type SkippedItem = ImportResult["skipped"][number];

/**
 * Tells a size as megabytes.
 * @param bytes The size in bytes.
 * @returns Such as "32.4 MB".
 */
function megabytes(bytes: number) {
    return `${(bytes / (1024 * 1024)).toFixed(1)} MB`;
}

/**
 * Tells a duration as minutes and seconds.
 * @param ms The duration in milliseconds.
 * @returns Such as "9 min 23 s", or "23 s" if under a minute.
 */
function durationText(ms: number) {
    const seconds = Math.round(ms / 1000);
    const minutes = Math.floor(seconds / 60);
    return minutes ? `${minutes} min ${seconds % 60} s` : `${seconds} s`;
}

// Skipped items of one reason: documents with their structure errors, and
// the files left out by the document that uses them.
/**
 * Makes an error message of the server readable in the message dialog,
 * which shows HTML: the text is escaped and its line breaks are kept.
 *
 * @param message The message as plain text.
 * @returns The message as HTML.
 */
function messageAsHtml(message: string): string {
    const element = document.createElement("div");
    element.textContent = message;
    return element.innerHTML.replace(/\n/g, "<br>");
}

// A file that was left out: its path, size and address in the source TIM.
interface SkippedFile {
    text: string;
    url?: string;
}

interface SkipGroup {
    reason: string;
    items: SkippedItem[];
    documents: {document: string; files: SkippedFile[]}[];
    // Files that are told without a document, with their sizes if known.
    files: SkippedFile[];
    // Documents that a sync kept on purpose, shown as one list.
    kept: SkippedItem[];
}

interface SkipGroups {
    plain: SkippedItem[];
    grouped: SkipGroup[];
}

interface SyncResult {
    push: ImportResult;
    pull: ImportResult;
}

// A sync that did nothing, as one side has no documents left.
interface EmptySide {
    empty_side: "here" | "remote";
    documents: number;
    synced_at: string;
}

type WhenEmpty = "restore" | "delete";

type TransferDirection = "push" | "pull" | "sync";

interface TransferResult {
    title: string;
    result: ImportResult;
    // Where the result's documents are: the remote TIM for push, this TIM for pull.
    origin: string;
    folder: string;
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
        <details class="zip-transfer" id="import-zip" [open]="open"
                 (toggle)="onToggle($event)">
        <summary>
            <span i18n="@@zipTransferSectionTitle">ZIP import and transfer between TIMs</span>
            <a href="#import-zip" class="headerlink" title="Permanent link to paragraph"
               i18n-title><span class="header-anchor">#</span></a>
        </summary>
        <div class="zip-transfer-body">
        <tim-alert severity="info" i18n>
            Changes are merged block by block. A ZIP exported from this TIM, a
            sync with another TIM, and tim_sync use the previous version as the
            common base. Conflicting lines are marked inside their block with
            Git's conflict lines (&lt;&lt;&lt;&lt;&lt;&lt;&lt;, =======,
            &gt;&gt;&gt;&gt;&gt;&gt;&gt;), and other conflicts with red TODO
            notes. A ZIP without a common base can only add blocks; blocks
            missing from it are kept and marked.
        </tim-alert>
        <details class="import-instructions">
            <summary i18n>Instructions and limitations</summary>
            <ol>
                <li i18n>Use “Sync with remote TIM” (or tim_sync) when both sides are edited. Then
                    resolve the conflicts, delete their markings and sync again.</li>
                <li i18n>Force push and force pull make the destination exactly
                    like the source: changes in the destination are overwritten,
                    and items missing from the source are moved to the trash.</li>
                <li i18n>In a sync, a document deleted on one side is deleted on
                    the other side too, unless it was changed there after the
                    last sync. Folders are not deleted.</li>
                <li i18n>A ZIP upload on this page does not delete documents or
                    folders.</li>
            </ol>
            <ul>
                <li i18n>For an older ZIP document, only new blocks with IDs are
                    imported; existing blocks and settings are not changed.
                    Timestamps alone cannot reliably detect conflicting edits.</li>
                <li i18n>By default, paragraphs missing from the ZIP are retained
                    and marked with a TODO. Selecting the delete option removes
                    them instead, except for settings paragraphs, which are kept.</li>
                <li i18n>Existing documents require edit access; creating a document
                    or folder requires edit access to its parent folder. Other
                    access checks may also prevent import.</li>
                <li i18n>Existing rights are preserved. For new items, rights are
                    restored for groups found by name; the importer remains an owner.
                    Check group names carefully when importing from another TIM.</li>
                <li i18n="@@zipImportIdsInstruction">The files of the documents are transferred with them.
                    When both TIMs have a machine id, documents, folders and files keep their ids
                    and creation times, so references by id work in both TIMs. Import as a copy
                    gives new ids, and the references between the imported items are changed to
                    them. Aliases and document history are not transferred.</li>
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
            <p i18n="@@zipImportDropOrPaste">Or drop a ZIP file here, or copy it in the file manager and press Ctrl+V.</p>
        </div>
        <label style="margin-right: 1em;">
            <input type="checkbox" style="margin-right: 0.5em;"
                   [(ngModel)]="deleteMissing" [disabled]="importing">
            <ng-container i18n>Delete paragraphs missing from the ZIP</ng-container>
        </label>
        <label style="margin-right: 1em;"
               title="New ids for all items, also from another TIM, so that the ZIP can be imported beside the originals"
               i18n-title="@@zipImportAsCopyTitle">
            <input type="checkbox" style="margin-right: 0.5em;"
                   [(ngModel)]="asCopy" [disabled]="importing">
            <ng-container i18n="@@zipImportAsCopy">Import as a copy (new ids)</ng-container>
        </label>
        <label style="margin-right: 1em;"
               title="A document here at the path of a document of the ZIP with another id gets the id of the ZIP and keeps its answers."
               i18n-title="@@zipImportAdoptTitle">
            <input type="checkbox" style="margin-right: 0.5em;"
                   [(ngModel)]="adopt" [disabled]="importing || asCopy">
            <ng-container i18n="@@zipImportAdopt">Use the ids of the ZIP</ng-container>
        </label>
        <button type="button" class="timButton" [disabled]="!file || importing"
                (click)="upload()" i18n>Import ZIP</button>
        <span *ngIf="importing" i18n>Importing...</span>
        <div *ngIf="result">
            <p i18n>Documents created: {{ result.created_documents.length }};
                updated: {{ result.updated_documents.length }};
                unchanged: {{ result.unchanged_documents.length }}.
                Folders created: {{ result.created_folders.length }}.</p>
            <p *ngIf="result.file_counts?.all" i18n="@@zipTransferFilesResult">Files: {{result.file_counts?.all}}, of which attached now {{result.file_counts?.attached}}.</p>
            <details *ngIf="result.missing_files?.length">
                <summary i18n="@@zipTransferMissingFiles">Files that the documents refer to but that are missing ({{result.missing_files?.length}})</summary>
                <ul>
                    <li *ngFor="let file of result.missing_files">{{file.document}}: {{file.path}}<ng-container *ngIf="file.reason"> &ndash; {{file.reason}}</ng-container></li>
                </ul>
            </details>
            <details *ngIf="result.attached_files?.length">
                <summary i18n="@@zipTransferAttachedFiles">Attached files</summary>
                <ul>
                    <li *ngFor="let file of result.attached_files">
                        {{file.path}} &rarr; <a [href]="documentUrl(file.document)" target="_blank" rel="noopener">{{file.document}}</a>
                    </li>
                </ul>
            </details>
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
                <p *ngIf="result.moved_documents?.length" i18n="@@zipMovedDocuments">Moved documents:</p>
                <ul><li *ngFor="let path of result.moved_documents">{{ path }}</li></ul>
                <p *ngIf="result.remapped_documents?.length" i18n="@@zipRemappedDocuments">Documents whose id references were changed to the new ids:</p>
                <ul><li *ngFor="let path of result.remapped_documents">{{ path }}</li></ul>
                <p *ngIf="result.adopted_documents?.length" i18n="@@zipAdoptedDocuments">Documents that got the ids of the other machine:</p>
                <ul><li *ngFor="let path of result.adopted_documents">{{ path }}</li></ul>
                <details *ngIf="result.restored_documents?.length">
                    <summary i18n="@@zipRestoredDocumentsCount">Documents restored from the trash: {{result.restored_documents?.length}}</summary>
                    <ul><li *ngFor="let path of result.restored_documents">{{path}}</li></ul>
                </details>
            </details>
            <div *ngIf="result.partial.length">
                <p i18n>Partially imported documents:</p>
                <ul><li *ngFor="let item of result.partial">
                    <a [href]="item.url" target="_blank" rel="noopener">{{ item.path }}</a>: {{ item.reason }}
                </li></ul>
            </div>
            <div *ngIf="result.structure_warnings?.length">
                <p>{{ result.structure_warnings![0].reason }}</p>
                <details *ngFor="let item of result.structure_warnings">
                    <summary>
                        <a [href]="item.url" target="_blank" rel="noopener">{{ item.path }}</a>
                        ({{ item.issues.length }})
                    </summary>
                    <ul><li *ngFor="let issue of item.issues">{{ issue }}</li></ul>
                </details>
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
                <ul *ngIf="skipGroups(result.skipped) as groups">
                    <li *ngFor="let item of groups.plain">
                        <a *ngIf="item.url; else plainPath" [href]="item.url"
                           target="_blank" rel="noopener">{{ item.path }}</a>
                        <ng-template #plainPath>{{ item.path }}</ng-template>: {{ item.reason }}
                    </li>
                    <li *ngFor="let group of groups.grouped">{{ group.reason }}
                        <details *ngIf="group.files.length" open>
                            <summary i18n="@@zipSkipFiles">Files ({{group.files.length}})</summary>
                            <ul><li *ngFor="let file of group.files"><a *ngIf="file.url; else plainFileName" [href]="file.url" target="_blank" rel="noopener">{{file.text}}</a><ng-template #plainFileName>{{file.text}}</ng-template></li></ul>
                        </details>
                        <details *ngFor="let item of group.items">
                            <summary>
                                <a *ngIf="item.url; else plainName" [href]="item.url"
                                   target="_blank" rel="noopener">{{ item.path }}</a>
                                <ng-template #plainName>{{ item.path }}</ng-template>
                                ({{ item.issues?.length }})
                            </summary>
                            <ul><li *ngFor="let issue of item.issues">{{ issue }}</li></ul>
                        </details>
                        <details *ngFor="let doc of group.documents">
                            <summary>
                                <a [href]="documentUrl(doc.document)" target="_blank"
                                   rel="noopener">{{ doc.document }}</a> ({{ doc.files.length }})
                            </summary>
                            <ul><li *ngFor="let file of doc.files"><a *ngIf="file.url; else plainFileName" [href]="file.url" target="_blank" rel="noopener">{{file.text}}</a><ng-template #plainFileName>{{file.text}}</ng-template></li></ul>
                        </details>
                        <details *ngIf="group.kept.length">
                            <summary i18n="@@zipSkipKeptDocuments">Documents ({{group.kept.length}})</summary>
                            <ul><li *ngFor="let item of group.kept">
                                <a *ngIf="item.url; else keptPath" [href]="item.url"
                                   target="_blank" rel="noopener">{{ item.path }}</a>
                                <ng-template #keptPath>{{ item.path }}</ng-template>
                            </li></ul>
                        </details>
                    </li>
                </ul>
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
        <p i18n="@@zipTransferKeyHelp">Push, pull and sync need an API key made on the remote TIM for the remote folder. A key for this folder is needed by tim_sync and by other TIMs that connect here.</p>
        <ul class="api-key-links">
            <li *ngIf="canManage">
                <a [href]="keyUrl('', folderPath)" target="_blank" rel="noopener"
                   i18n="@@zipTransferLocalKey">Create an API key for this folder</a>
            </li>
            <ng-container *ngIf="remote.folder.trim()">
                <li *ngFor="let url of remoteUrls()">
                    <a [href]="keyUrl(url, remote.folder.trim())" target="_blank" rel="noopener"
                       i18n="@@zipTransferRemoteKey">Create an API key for the remote folder on {{hostOf(url)}}</a>
                </li>
            </ng-container>
        </ul>
        <div>
            <div class="form-group">
                <label for="remote-tim-url" i18n>Remote TIM address</label>
                <span id="remote-tim-url-help" i18n="@@zipPushAddressHelp"> — Server address including https://, without a document path; trailing slash optional.</span>
                <span id="remote-tim-urls-help" i18n="@@zipPushAddressesHelp"> Several addresses, such as exam machines, can be separated by commas; they get a force push.</span>
                <input id="remote-tim-url" type="url" class="form-control"
                       [(ngModel)]="remote.url"
                       (blur)="onRemoteUrlChange(remote.url); readSyncState()"
                       (paste)="onRemoteUrlPaste($event)"
                       placeholder="https://example.tim.education"
                       aria-describedby="remote-tim-url-help remote-tim-urls-help">
            </div>
            <p *ngIf="usesHttp()" role="alert" i18n="@@zipPushHttpWarning">HTTP is unencrypted: the key, PIN and ZIP may be visible on the network.</p>
            <div class="form-group">
                <label for="remote-tim-folder" i18n>Remote folder path</label>
                <span id="remote-tim-folder-help" i18n> — TIM folder path without
                    /manage/ or /view/ and without leading or trailing slashes.</span>
                <input id="remote-tim-folder" type="text" class="form-control"
                       [(ngModel)]="remote.folder"
                       (blur)="onRemoteFolderChange(remote.folder); readSyncState()"
                       (paste)="onRemoteFolderPaste($event)"
                       placeholder="users/username/folder"
                       aria-describedby="remote-tim-folder-help">
            </div>
            <div class="form-group">
                <label for="remote-tim-user" i18n>Remote TIM username</label>
                <input id="remote-tim-user" type="text" class="form-control"
                       [(ngModel)]="remote.username">
            </div>
            <div class="form-group">
                <label for="remote-tim-prefix" i18n="@@zipPushKey">API key</label>
                <input id="remote-tim-prefix" type="text" class="form-control"
                       autocomplete="off" [(ngModel)]="remote.keyPrefix">
            </div>
            <div class="form-group">
                <label for="remote-tim-pin" i18n="@@zipPushPin">PIN (not saved)</label>
                <!-- one-time-code and the ignore attributes keep password
                     managers from suggesting saved passwords over the buttons. -->
                <input id="remote-tim-pin" type="password" class="form-control"
                       autocomplete="one-time-code" data-lpignore="true" data-1p-ignore
                       data-bwignore [(ngModel)]="remotePin">
            </div>
            <div class="checkbox">
                <label>
                    <input type="checkbox" [(ngModel)]="remoteForce" [disabled]="pushing"
                           aria-describedby="remote-tim-force-help">
                    <ng-container i18n="@@zipTransferForce">Force: make the destination exactly like the source</ng-container>
                </label>
                <span id="remote-tim-force-help" class="help-block" i18n="@@zipTransferForceHelp">Force does not merge. Documents get the source content, and documents and folders missing from the source are moved to the trash in the destination. Sync cannot be forced.</span>
            </div>
            <div class="checkbox">
                <label>
                    <input type="checkbox" [(ngModel)]="remoteLargeFiles" [disabled]="pushing"
                           aria-describedby="remote-tim-large-files-help">
                    <ng-container i18n="@@zipTransferLargeFiles">Transfer also large files</ng-container>
                </label>
                <span id="remote-tim-large-files-help" class="help-block" i18n="@@zipTransferLargeFilesHelp">Without this, files over the size limit of TIM (20 MB by default) are left out and listed in the result. Large files, such as videos, can take several minutes. A file that the destination already has is not sent again.</span>
            </div>
            <div class="checkbox">
                <label>
                    <input type="checkbox" [(ngModel)]="remoteAllowDeletions" [disabled]="pushing"
                           aria-describedby="remote-tim-allow-deletions-help">
                    <ng-container i18n="@@zipTransferAllowDeletions">Allow large deletions</ng-container>
                </label>
                <span id="remote-tim-allow-deletions-help" class="help-block" i18n="@@zipTransferAllowDeletionsHelp">Without this, a transfer that would move more than a quarter of the documents of a folder (and more than 10) to the trash deletes nothing and lists them in the result. Check the list, and transfer again with this if the deletions are meant. Force always deletes.</span>
            </div>
            <div class="checkbox">
                <label>
                    <input type="checkbox" [(ngModel)]="remoteAdopt" [disabled]="pushing"
                           aria-describedby="remote-tim-adopt-help">
                    <ng-container i18n="@@zipTransferAdopt">Match the same paths by id</ng-container>
                </label>
                <span id="remote-tim-adopt-help" class="help-block" i18n="@@zipTransferAdoptHelp">Use this if a transfer stopped because the same paths have different documents. In a pull, the documents of this machine get the ids of the remote TIM, in a push the other way round, and they keep their answers. Does not work in a sync, and does not change the ids of an official TIM, such as tim.jyu.fi.</span>
            </div>
            <p *ngIf="remoteUrls().length > 1" role="status" i18n="@@zipPushSeveralHelp">This connection has {{remoteUrls().length}} addresses, so only a force push to each of them is possible: the files would share a common base with at most one of them. To sync or pull, use one address.</p>
            <div class="transfer-buttons">
            <button type="button" class="timButton" (click)="saveRemote()" i18n>Save connection</button>
            <button type="button" class="timButton" (click)="transferRemote('sync')"
                    [disabled]="!canTransfer() || remoteForce || remoteAdopt || remoteUrls().length > 1"
                    i18n="@@zipSyncButton">Sync with remote TIM</button>
            <button type="button" class="timButton" (click)="transferRemote('push')"
                    [disabled]="!canTransfer()"
                    i18n="@@zipPushButton">Push to remote TIM</button>
            <button type="button" class="timButton" (click)="transferRemote('pull')"
                    [disabled]="!canTransfer() || remoteUrls().length > 1"
                    i18n="@@zipPullButton">Pull from remote TIM</button>
            <span *ngIf="pushing" role="status"><ng-container i18n="@@zipTransferWorking">Transferring...</ng-container>
                {{ transferProgress }} ({{ transferSeconds }} s)</span>
            <span *ngIf="!pushing && transferTook" role="status" i18n="@@zipTransferTook">The transfer took {{transferTook}}.</span>
            </div>
            <p class="help-block" i18n="@@zipSyncHelp">Sync pushes this folder to the remote TIM and then pulls the merged result back, so both folders end up the same.</p>
            <p *ngIf="canManage && syncedAt" class="help-block" i18n="@@zipLastSync">Last synced with this remote folder {{syncedAt | date:'short'}}. Documents deleted on one side after that are deleted on the other too, unless they were edited there.</p>
            <p *ngIf="canManage && syncedAt === null" class="help-block" i18n="@@zipNeverSynced">Not synced with this remote folder before: the first sync deletes nothing.</p>
            <div *ngIf="emptySide" class="alert alert-warning" role="alert">
                <ng-container *ngIf="emptySide.empty_side === 'here'">
                    <p i18n="@@zipEmptyHere">Nothing was transferred yet. This folder has no documents left, but the remote folder has {{emptySide.documents}}. The folders were last synced {{emptySide.synced_at | date:'short'}}. What do you want to do?</p>
                    <div class="transfer-buttons">
                    <button type="button" class="timButton" (click)="syncEmpty('restore')" i18n="@@zipEmptyHereRestore">Bring the documents back here</button>
                    <button type="button" class="timButton" (click)="syncEmpty('delete')" i18n="@@zipEmptyHereDelete">Delete them on the remote TIM too</button>
                    <button type="button" class="timButton" (click)="emptySide = undefined" i18n="@@zipEmptyCancel">Cancel</button>
                    </div>
                </ng-container>
                <ng-container *ngIf="emptySide.empty_side === 'remote'">
                    <p i18n="@@zipEmptyRemote">Nothing was transferred yet. The remote folder has no documents left, but this folder has {{emptySide.documents}}. The folders were last synced {{emptySide.synced_at | date:'short'}}. What do you want to do?</p>
                    <div class="transfer-buttons">
                    <button type="button" class="timButton" (click)="syncEmpty('restore')" i18n="@@zipEmptyRemoteRestore">Send the documents to the remote TIM again</button>
                    <button type="button" class="timButton" (click)="syncEmpty('delete')" i18n="@@zipEmptyRemoteDelete">Delete them here too</button>
                    <button type="button" class="timButton" (click)="emptySide = undefined" i18n="@@zipEmptyCancel">Cancel</button>
                    </div>
                </ng-container>
            </div>
            <p *ngIf="remoteSaved" role="status" i18n>
                Connection saved in this browser; the PIN was not saved.
            </p>
            <p *ngIf="remoteCleared" role="status" i18n>
                Connection removed from this browser.
            </p>
            <p *ngIf="remoteStorageError" role="alert" i18n>
                Could not access the saved connection in this browser.
            </p>
            <div *ngFor="let failure of transferFailures" role="alert">
                <h5 i18n="@@zipPushFailedTitle">Push failed: {{failure.url}}</h5>
                <p class="zip-error">{{failure.message}}</p>
            </div>
            <div *ngFor="let t of transferResults">
                <h5>{{t.title}}</h5>
                <p i18n="@@zipPushResult">Documents created: {{t.result.created_documents.length}}; updated: {{t.result.updated_documents.length}}; unchanged: {{t.result.unchanged_documents.length}}. Folders created: {{t.result.created_folders.length}}.</p>
                <details *ngIf="t.result.created_documents.length || t.result.updated_documents.length">
                    <summary i18n="@@zipTransferChangedDocs">Created and updated documents</summary>
                    <ul>
                        <li *ngFor="let path of t.result.created_documents.concat(t.result.updated_documents)">
                            <a [href]="transferUrl(t, path)" target="_blank" rel="noopener">{{path}}</a>
                        </li>
                    </ul>
                </details>
                <details *ngIf="t.result.adopted_documents?.length">
                    <summary i18n="@@zipAdoptedDocumentsCount">Documents that got the ids of the other machine: {{t.result.adopted_documents?.length}}</summary>
                    <ul><li *ngFor="let path of t.result.adopted_documents">{{path}}</li></ul>
                </details>
                <details *ngIf="t.result.restored_documents?.length">
                    <summary i18n="@@zipRestoredDocumentsCount">Documents restored from the trash: {{t.result.restored_documents?.length}}</summary>
                    <ul><li *ngFor="let path of t.result.restored_documents">{{path}}</li></ul>
                </details>
                <p *ngIf="t.result.file_counts?.all" i18n="@@zipTransferFilesResult">Files: {{t.result.file_counts?.all}}, of which attached now {{t.result.file_counts?.attached}}.</p>
                <details *ngIf="t.result.missing_files?.length">
                    <summary i18n="@@zipTransferMissingFiles">Files that the documents refer to but that are missing ({{t.result.missing_files?.length}})</summary>
                    <ul>
                        <li *ngFor="let file of t.result.missing_files">{{file.document}}: {{file.path}}<ng-container *ngIf="file.reason"> &ndash; {{file.reason}}</ng-container></li>
                    </ul>
                </details>
                <details *ngIf="t.result.attached_files?.length">
                    <summary i18n="@@zipTransferAttachedFiles">Attached files</summary>
                    <ul>
                        <li *ngFor="let file of t.result.attached_files">
                            {{file.path}} &rarr; <a [href]="transferUrl(t, file.document)" target="_blank" rel="noopener">{{file.document}}</a>
                        </li>
                    </ul>
                </details>
                <div *ngIf="summaryRows(t.result) as rows">
                    <p *ngIf="rows.length" i18n="@@zipTransferSummary">Merged changes by document:</p>
                    <ul>
                        <li *ngFor="let row of rows">
                            <a [href]="transferUrl(t, row.path)" target="_blank" rel="noopener">{{row.path}}</a>:
                            <span i18n="@@zipTransferSummaryCounts">changed {{row.counts.changed}}, added {{row.counts.added}}, deleted {{row.counts.deleted}}, moved {{row.counts.moved}}, conflicts {{row.counts.conflicts}}</span>
                        </li>
                    </ul>
                </div>
                <p *ngIf="t.result.sync_state_saved === false" role="alert" i18n="@@zipSyncStateNotSaved">The times of the TIMs could not be read, so this sync was not saved as the starting point of the next one. Sync again.</p>
                <div *ngIf="t.result.deleted?.length">
                    <p i18n="@@zipTransferDeleted">Moved to the trash:</p>
                    <ul><li *ngFor="let path of t.result.deleted">{{path}}</li></ul>
                </div>
                <div *ngIf="t.result.not_recreated?.length">
                    <p i18n="@@zipTransferNotRecreated">Not created again, because they were deleted here after the last sync:</p>
                    <ul><li *ngFor="let path of t.result.not_recreated">{{path}}</li></ul>
                </div>
                <p *ngIf="t.result.skipped.length || t.result.partial.length || t.result.structure_warnings?.length || t.result.marked.length || t.result.rights_issues.length" i18n="@@zipTransferIssues">Review these import warnings in the destination folder:</p>
                <ul>
                    <ng-container *ngIf="skipGroups(t.result.skipped) as groups">
                    <li *ngFor="let item of groups.plain">
                        <a *ngIf="item.kind !== 'file'; else plainFile" [href]="transferUrl(t, item.path, item.url)" target="_blank" rel="noopener">{{item.path}}</a>
                        <ng-template #plainFile>{{item.path}}</ng-template>: {{item.reason}}
                    </li>
                    <li *ngFor="let group of groups.grouped">{{group.reason}}
                        <details *ngIf="group.files.length" open>
                            <summary i18n="@@zipSkipFiles">Files ({{group.files.length}})</summary>
                            <ul><li *ngFor="let file of group.files"><a *ngIf="file.url; else plainFileName" [href]="file.url" target="_blank" rel="noopener">{{file.text}}</a><ng-template #plainFileName>{{file.text}}</ng-template></li></ul>
                        </details>
                        <details *ngFor="let item of group.items">
                            <summary>
                                <a [href]="transferUrl(t, item.path, item.url)" target="_blank" rel="noopener">{{item.path}}</a>
                                ({{item.issues?.length}})
                                <a *ngIf="item.source_url" [href]="item.source_url" target="_blank" rel="noopener"
                                   i18n="@@zipTransferOpenSource">Open where it came from</a>
                            </summary>
                            <ul><li *ngFor="let issue of item.issues">{{issue}}</li></ul>
                        </details>
                        <details *ngFor="let doc of group.documents">
                            <summary>
                                <a [href]="transferUrl(t, doc.document)" target="_blank" rel="noopener">{{doc.document}}</a>
                                ({{doc.files.length}})
                            </summary>
                            <ul><li *ngFor="let file of doc.files"><a *ngIf="file.url; else plainFileName" [href]="file.url" target="_blank" rel="noopener">{{file.text}}</a><ng-template #plainFileName>{{file.text}}</ng-template></li></ul>
                        </details>
                        <details *ngIf="group.kept.length">
                            <summary i18n="@@zipSkipKeptDocuments">Documents ({{group.kept.length}})</summary>
                            <ul><li *ngFor="let item of group.kept">
                                <a [href]="transferUrl(t, item.path, item.url)" target="_blank" rel="noopener">{{item.path}}</a>
                            </li></ul>
                        </details>
                    </li>
                    </ng-container>
                    <li *ngFor="let item of t.result.partial">
                        <a [href]="transferUrl(t, item.path, item.url)" target="_blank" rel="noopener">{{item.path}}</a>: {{item.reason}}
                    </li>
                    <li *ngIf="t.result.structure_warnings?.length">{{t.result.structure_warnings![0].reason}}
                        <details *ngFor="let item of t.result.structure_warnings">
                            <summary>
                                <a [href]="transferUrl(t, item.path, item.url)" target="_blank" rel="noopener">{{item.path}}</a>
                                ({{item.issues.length}})
                                <a *ngIf="item.source_url" [href]="item.source_url" target="_blank" rel="noopener"
                                   i18n="@@zipTransferOpenSource">Open where it came from</a>
                            </summary>
                            <ul><li *ngFor="let issue of item.issues">{{issue}}</li></ul>
                        </details>
                    </li>
                    <li *ngFor="let path of t.result.marked">
                        <a [href]="transferUrl(t, path)" target="_blank" rel="noopener">{{path}}</a>:
                        <span i18n="@@zipTransferMarked">contains conflict or missing-block markers</span>
                    </li>
                    <li *ngFor="let item of t.result.rights_issues">{{item.path}}: {{item.reason}}</li>
                </ul>
            </div>
        </div>
        </div>
        </details>
    `,
    styles: [
        `
        .zip-error {
            white-space: pre-line;
        }
        .zip-transfer {
            border: 1px solid #ddd;
            border-radius: 4px;
            margin-bottom: 20px;
        }
        /* The marker of HTML5 tells that the section opens and closes;
           Bootstrap's display: block would hide it. */
        .zip-transfer > summary {
            display: list-item;
            list-style: inside disclosure-closed;
            cursor: pointer;
            padding: 10px 15px;
            background-color: #f5f5f5;
            border-radius: 4px;
        }
        .zip-transfer[open] > summary {
            list-style-type: disclosure-open;
            border-bottom: 1px solid #ddd;
            border-radius: 4px 4px 0 0;
        }
        .zip-transfer > summary:hover > span {
            text-decoration: underline;
        }
        .zip-transfer-body {
            padding: 15px;
        }
        .api-key-links {
            padding-left: 1.2em;
        }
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
        /* Bootstrap gives every summary display: block, which hides the
           marker of HTML5; list-item brings it back, so that a row that opens
           looks so. The rows with their own marker are left as they are. */
        details:not(.zip-transfer):not(.import-instructions) > summary {
            display: list-item;
            cursor: pointer;
        }
        details:not(.zip-transfer):not(.import-instructions) > summary:hover {
            text-decoration: underline;
        }
        /* Bottom margin keeps wrapped buttons apart on narrow screens. */
        .transfer-buttons .timButton {
            margin: 0 0.5em 0.5em 0;
        }
    `,
    ],
})
export class ImportFolderComponent {
    private skipGroupCache = new WeakMap<SkippedItem[], SkipGroups>();
    file?: File;
    importing = false;
    deleteMissing = false;
    asCopy = false;
    adopt = false;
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
    remoteForce = false;
    remoteLargeFiles = false;
    remoteAllowDeletions = false;
    remoteAdopt = false;
    pushing = false;
    // What the server tells that the running transfer is doing, and for
    // how long it has run.
    transferProgress = "";
    transferSeconds = 0;
    // How long the last transfer took; stays on the page until the next one.
    transferTook?: string;
    private activeProgress = "";
    transferResults: TransferResult[] = [];
    // Set when a sync asks what to do with a side that has no documents left,
    // with the address and folder that it asks about.
    emptySide?: EmptySide & {url: string; folder: string};
    // The last sync with the remote folder of the fields: null if there was
    // none, undefined if it is not known.
    syncedAt?: string | null;
    transferFailures: {url: string; message: string}[] = [];

    private readonly remoteStorageKey = `tim.remote-connection.${
        itemglobals().current_user.id
    }.${itemglobals().curr_item.id}`;

    // The section is closed unless the address points to it.
    open = location.hash === "#import-zip";
    readonly canManage = itemglobals().curr_item.rights.manage;
    readonly folderPath = itemglobals().curr_item.path;

    constructor(private http: HttpClient) {
        this.loadSavedRemote();
    }

    ngOnInit() {
        window.addEventListener("hashchange", this.openOnHash);
        void this.readSyncState();
    }

    ngOnDestroy() {
        window.removeEventListener("hashchange", this.openOnHash);
    }

    private openOnHash = () => {
        if (location.hash === "#import-zip") {
            this.open = true;
        }
    };

    onToggle(event: Event) {
        this.open = (event.target as HTMLDetailsElement).open;
    }

    /** The settings page of a TIM (this one if base is empty), with a new
     * ZIP synchronization key for the folder filled in. */
    keyUrl(base: string, folder: string): string {
        const query = new URLSearchParams({
            apiKeyScope: "zip_push",
            apiKeyTarget: folder,
        });
        return `${base}/settings?${query.toString()}#prefs_personalApiKeys`;
    }

    hostOf(url: string): string {
        try {
            return new URL(url).host;
        } catch {
            return url;
        }
    }

    private normalizeRemoteFolder(rawPath: string): string {
        let value = rawPath.trim();
        if (!value) {
            return "";
        }
        if (/^https?:\/\//i.test(value)) {
            try {
                value = new URL(value).pathname;
            } catch {
                return value.replace(/^\/+|\/+$/g, "");
            }
        }
        value = value.replace(/^\/+|\/+$/g, "");
        if (value === "view" || value === "manage") {
            return "";
        }
        if (value.startsWith("view/")) {
            value = value.slice("view/".length);
        } else if (value.startsWith("manage/")) {
            value = value.slice("manage/".length);
        }
        return value.replace(/^\/+|\/+$/g, "");
    }

    private parseStoredRemote(raw: string): RemoteConnection | undefined {
        const parsed: unknown = JSON.parse(raw);
        if (typeof parsed !== "object" || parsed === null) {
            return undefined;
        }
        const fields = parsed as Record<string, unknown>;
        if (
            typeof fields.url !== "string" ||
            typeof fields.folder !== "string" ||
            typeof fields.username !== "string" ||
            typeof fields.keyPrefix !== "string"
        ) {
            return undefined;
        }
        return {
            url: fields.url,
            folder: fields.folder,
            username: fields.username,
            keyPrefix: fields.keyPrefix,
        };
    }

    private loadSavedRemote() {
        let stored: string | null;
        try {
            stored = localStorage.getItem(this.remoteStorageKey);
        } catch {
            this.remoteStorageError = true;
            return;
        }

        if (!stored) {
            this.remote.username = itemglobals().current_user.name;
            return;
        }

        try {
            const loaded = this.parseStoredRemote(stored);
            if (!loaded) {
                this.remoteStorageError = true;
                return;
            }
            this.remote = loaded;
        } catch {
            this.remoteStorageError = true;
        }
    }

    private parseRemoteUrl(rawValue: string): {url: string; folder?: string} {
        const trimmed = rawValue.trim();
        if (!trimmed) {
            return {url: ""};
        }
        try {
            const parsed = new URL(trimmed);
            if (parsed.protocol !== "http:" && parsed.protocol !== "https:") {
                return {url: trimmed.replace(/\/+$/, "")};
            }
            const baseUrl = `${parsed.protocol}//${parsed.host}`.replace(
                /\/+$/,
                ""
            );
            const folderPath = this.normalizeRemoteFolder(parsed.pathname);
            return folderPath
                ? {url: baseUrl, folder: folderPath}
                : {url: baseUrl};
        } catch {
            return {url: trimmed.replace(/\/+$/, "")};
        }
    }

    private extractHostIfUrl(rawValue: string): string | undefined {
        const trimmed = rawValue.trim();
        if (!trimmed) {
            return undefined;
        }
        try {
            const parsed = new URL(trimmed);
            if (parsed.protocol !== "http:" && parsed.protocol !== "https:") {
                return undefined;
            }
            return this.normalizeBaseUrl(`${parsed.protocol}//${parsed.host}`);
        } catch {
            return undefined;
        }
    }

    private applyFolderInput(rawValue: string) {
        const extractedHost = this.extractHostIfUrl(rawValue);
        if (extractedHost && !this.normalizeBaseUrl(this.remote.url)) {
            this.remote.url = extractedHost;
            this.suggestKeyPrefixIfEmpty();
        }
        this.remote.folder = this.normalizeRemoteFolder(rawValue);
    }

    onRemoteFolderChange(value: string) {
        this.remote.folder = this.normalizeRemoteFolder(value);
    }

    onRemoteFolderPaste(event: ClipboardEvent) {
        const pasted = event.clipboardData?.getData("text");
        if (pasted === undefined) {
            return;
        }
        event.preventDefault();
        this.applyFolderInput(pasted);
    }

    /** Return the remote addresses: one, or several separated by commas. */
    remoteUrls(): string[] {
        return this.remote.url
            .split(",")
            .map((part) => this.parseRemoteUrl(part).url)
            .filter((url) => url);
    }

    usesHttp(): boolean {
        return this.remoteUrls().some((url) =>
            url.toLowerCase().startsWith("http://")
        );
    }

    onRemoteUrlChange(value: string) {
        if (value.includes(",")) {
            // A folder in several pasted addresses is not used: it is the
            // same for all of them and has its own field.
            this.remote.url = value
                .split(",")
                .map((part) => this.parseRemoteUrl(part).url)
                .filter((url) => url)
                .join(", ");
            return;
        }
        const parsed = this.parseRemoteUrl(value);
        this.remote.url = parsed.url;
        if (parsed.folder !== undefined) {
            this.remote.folder = parsed.folder;
        }
        this.suggestKeyPrefixIfEmpty();
    }

    onRemoteUrlPaste(event: ClipboardEvent) {
        const pasted = event.clipboardData?.getData("text");
        if (!pasted) {
            return;
        }
        // The text that the settings page copies when an API key is made:
        // the address of the folder, the username and the key.
        const parts = pasted.trim().split(/\s+/);
        if (parts.length === 4 && parts[0] === "tim-transfer") {
            const copied = this.parseRemoteUrl(parts[1]);
            if (copied.folder !== undefined) {
                event.preventDefault();
                this.remote.url = copied.url;
                this.remote.folder = copied.folder;
                this.remote.username = parts[2];
                this.remote.keyPrefix = parts[3];
                return;
            }
        }
        const parsed = this.parseRemoteUrl(pasted);
        if (parsed.folder !== undefined && !pasted.includes(",")) {
            event.preventDefault();
            this.remote.url = parsed.url;
            this.remote.folder = parsed.folder;
            this.suggestKeyPrefixIfEmpty();
        }
    }

    private normalizeBaseUrl(rawUrl: string): string {
        return rawUrl.trim().replace(/\/+$/, "");
    }

    private findSavedKeyPrefixForUrl(rawUrl: string): string | undefined {
        const targetUrl = this.normalizeBaseUrl(rawUrl);
        if (!targetUrl) {
            return undefined;
        }
        let fallbackKey: string | undefined;
        const targetUser = this.remote.username.trim();
        try {
            for (let i = 0; i < localStorage.length; i++) {
                const storageKey = localStorage.key(i);
                if (
                    !storageKey ||
                    !storageKey.startsWith("tim.remote-connection.")
                ) {
                    continue;
                }
                const raw = localStorage.getItem(storageKey);
                if (!raw) {
                    continue;
                }
                const conn = this.parseStoredRemote(raw);
                if (!conn) {
                    continue;
                }
                const connUrl = this.normalizeBaseUrl(conn.url);
                const key = conn.keyPrefix.trim();
                if (connUrl !== targetUrl || !key) {
                    continue;
                }
                if (targetUser && conn.username.trim() === targetUser) {
                    return key;
                }
                if (!fallbackKey) {
                    fallbackKey = key;
                }
            }
        } catch {
            return undefined;
        }
        return fallbackKey;
    }

    private suggestKeyPrefixIfEmpty() {
        if (this.remote.keyPrefix.trim()) {
            return;
        }
        const suggested = this.findSavedKeyPrefixForUrl(this.remote.url);
        if (suggested) {
            this.remote.keyPrefix = suggested;
        }
    }

    saveRemote() {
        this.normalizeRemoteFields();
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

    canTransfer(): boolean {
        return (
            !this.pushing &&
            !!this.remote.url.trim() &&
            !!this.remote.folder.trim() &&
            !!this.remote.username.trim() &&
            !!this.remote.keyPrefix.trim() &&
            !!this.remotePin
        );
    }

    /**
     * Group the skipped items for showing: the documents with structure
     * errors and the files left out, by their document if it is told, each
     * under its reason said once. The groups are made once for each result, so that
     * the open state of their details stays when the view is checked.
     * @param skipped The skipped items of a result.
     * @returns The items shown alone, and the groups.
     */
    skipGroups(skipped: SkippedItem[]): SkipGroups {
        const cached = this.skipGroupCache.get(skipped);
        if (cached) {
            return cached;
        }
        const plain: SkippedItem[] = [];
        const byReason = new Map<string, SkipGroup>();
        const groupOf = (reason: string) => {
            let group = byReason.get(reason);
            if (!group) {
                group = {reason, items: [], documents: [], files: [], kept: []};
                byReason.set(reason, group);
            }
            return group;
        };
        const fileCounts = new Map<string, number>();
        for (const item of skipped) {
            if (item.kind === "file" && !item.document) {
                fileCounts.set(
                    item.reason,
                    (fileCounts.get(item.reason) ?? 0) + 1
                );
            }
        }
        for (const item of skipped) {
            if (item.kind === "kept" || item.kind === "braked") {
                groupOf(item.reason).kept.push(item);
            } else if (item.issues?.length) {
                groupOf(item.reason).items.push(item);
            } else if (item.document) {
                const group = groupOf(item.reason);
                let doc = group.documents.find(
                    (d) => d.document === item.document
                );
                if (!doc) {
                    doc = {document: item.document, files: []};
                    group.documents.push(doc);
                }
                doc.files.push({text: item.path, url: item.source_url});
            } else if (
                item.size !== undefined ||
                (fileCounts.get(item.reason) ?? 0) > 1
            ) {
                groupOf(item.reason).files.push({
                    text:
                        item.size === undefined
                            ? item.path
                            : `${item.path} (${megabytes(item.size)})`,
                    url: item.source_url,
                });
            } else {
                plain.push(item);
            }
        }
        const groups = {plain, grouped: [...byReason.values()]};
        this.skipGroupCache.set(skipped, groups);
        return groups;
    }

    summaryRows(result: ImportResult) {
        return Object.entries(result.summary ?? {}).map(([path, counts]) => ({
            path,
            counts,
        }));
    }

    private async confirmForce(
        direction: "push" | "pull",
        urls: string[]
    ): Promise<boolean> {
        let message =
            direction === "push"
                ? $localize`:@@zipForcePushConfirm:Make the remote folder exactly like this folder? Changes made only in the remote folder are lost, and remote documents and folders that are not in this folder are moved to the trash.`
                : $localize`:@@zipForcePullConfirm:Make this folder exactly like the remote folder? Changes made only in this folder are lost, and documents and folders that are not in the remote folder are moved to the trash.`;
        if (urls.length > 1) {
            message +=
                " " +
                $localize`:@@zipForcePushSeveral:This is done on each of: ${urls.join(
                    ", "
                )}:urls:.`;
        }
        return showConfirm(
            $localize`:@@zipForceConfirmTitle:Force transfer`,
            message
        );
    }

    /**
     * Normalize the address and folder fields. They are normalized only when
     * the user leaves them or uses them, so that typing is not disturbed:
     * for example, a partly typed IP address would be completed by URL parsing.
     */
    private normalizeRemoteFields() {
        this.onRemoteUrlChange(this.remote.url);
        this.onRemoteFolderChange(this.remote.folder);
    }

    /** Read when this folder was last synced with the remote folder. */
    async readSyncState() {
        const url = this.remote.url.trim();
        const folder = this.remote.folder.trim();
        this.syncedAt = undefined;
        this.forgetOldQuestion();
        if (
            !this.canManage ||
            !url ||
            !folder ||
            this.remoteUrls().length > 1
        ) {
            return;
        }
        const response = await toPromise(
            this.http.get<{synced_at: string | null}>(
                `/manage/zip-push/${itemglobals().curr_item.id}/state`,
                {params: {url, folder}}
            )
        );
        if (
            response.ok &&
            url === this.remote.url.trim() &&
            folder === this.remote.folder.trim()
        ) {
            this.syncedAt = response.result.synced_at;
        }
    }

    /** Remove the question of an empty folder if the fields name another one. */
    private forgetOldQuestion() {
        if (
            this.emptySide?.url !== this.remoteUrls().join() ||
            this.emptySide.folder !== this.remote.folder.trim()
        ) {
            this.emptySide = undefined;
        }
    }

    /**
     * Sync folders one of which has no documents left.
     * @param whenEmpty Whether to restore them there or to delete them on the
     * other side too.
     */
    async syncEmpty(whenEmpty: WhenEmpty) {
        this.normalizeRemoteFields();
        this.forgetOldQuestion();
        if (this.emptySide) {
            await this.transferRemote("sync", whenEmpty);
        }
    }

    async transferRemote(direction: TransferDirection, whenEmpty?: WhenEmpty) {
        this.normalizeRemoteFields();
        if (!this.canTransfer()) {
            return;
        }
        const urls = this.remoteUrls();
        if (urls.length > 1 && direction !== "push") {
            return;
        }
        const force =
            direction !== "sync" && (this.remoteForce || urls.length > 1);
        if (force && !(await this.confirmForce(direction, urls))) {
            return;
        }
        this.pushing = true;
        const started = Date.now();
        this.transferTook = undefined;
        this.emptySide = undefined;
        this.transferResults = [];
        this.transferFailures = [];
        if (urls.length > 1) {
            for (const url of urls) {
                await this.transferOne(direction, url, force, true);
            }
        } else {
            await this.transferOne(direction, urls[0], force, false, whenEmpty);
        }
        this.pushing = false;
        if (!this.emptySide) {
            this.transferTook = durationText(Date.now() - started);
        }
        await this.readSyncState();
    }

    /**
     * Show what the server tells that a transfer is doing.
     *
     * @param progress The progress id of the transfer.
     */
    private async readProgress(progress: string) {
        const response = await toPromise(
            this.http.get<{text?: string}>(`/manage/zip-progress/${progress}`)
        );
        if (
            response.ok &&
            response.result.text &&
            progress === this.activeProgress
        ) {
            this.transferProgress = response.result.text;
        }
    }

    /**
     * Run one transfer and add its result to the shown results.
     *
     * @param direction Transfer direction.
     * @param remoteUrl Address of the remote TIM.
     * @param force Whether the destination becomes exactly like the source.
     * @param several Whether this is one of several pushes: then a failure is
     * shown with the others instead of in a dialog.
     * @param whenEmpty What a sync does if one side has no documents left.
     */
    private async transferOne(
        direction: TransferDirection,
        remoteUrl: string,
        force: boolean,
        several: boolean,
        whenEmpty?: WhenEmpty
    ) {
        const remoteFolder = this.remote.folder.trim();
        const suffix = direction === "push" ? "" : `/${direction}`;
        const progress = Array.from(
            crypto.getRandomValues(new Uint8Array(16)),
            (b) => b.toString(16).padStart(2, "0")
        ).join("");
        const started = Date.now();
        this.transferProgress = "";
        this.transferSeconds = 0;
        this.activeProgress = progress;
        const poll = window.setInterval(() => {
            this.transferSeconds = Math.round((Date.now() - started) / 1000);
            void this.readProgress(progress);
        }, 2000);
        const response = await toPromise<
            ImportResult | SyncResult | EmptySide,
            AngularError
        >(
            this.http.post<ImportResult | SyncResult | EmptySide>(
                `/manage/zip-push/${itemglobals().curr_item.id}${suffix}`,
                {
                    url: remoteUrl,
                    folder: remoteFolder,
                    username: this.remote.username.trim(),
                    key: this.remote.keyPrefix.trim(),
                    pin: this.remotePin,
                    force: force,
                    large_files: this.remoteLargeFiles,
                    allow_deletions: this.remoteAllowDeletions,
                    adopt: this.remoteAdopt,
                    progress: progress,
                    when_empty: whenEmpty,
                }
            )
        );
        window.clearInterval(poll);
        this.activeProgress = "";
        this.transferProgress = "";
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
            if (several) {
                this.transferFailures.push({url: remoteUrl, message});
            } else {
                await showMessageDialog(messageAsHtml(message));
            }
            return;
        }
        const pushed = (result: ImportResult): TransferResult => ({
            title: several
                ? $localize`:@@zipPushResultTitleUrl:Push: ${remoteUrl}:url:`
                : $localize`:@@zipPushResultTitle:Push: remote TIM`,
            result,
            origin: remoteUrl,
            folder: remoteFolder,
        });
        const pulled = (result: ImportResult): TransferResult => ({
            title: $localize`:@@zipPullResultTitle:Pull: this TIM`,
            result,
            origin: "",
            folder: itemglobals().curr_item.path,
        });
        const result = response.result;
        if ("empty_side" in result) {
            this.emptySide = {...result, url: remoteUrl, folder: remoteFolder};
            return;
        }
        if (direction === "sync") {
            const sync = result as SyncResult;
            this.transferResults.push(pushed(sync.push), pulled(sync.pull));
        } else if (direction === "push") {
            this.transferResults.push(pushed(result as ImportResult));
        } else {
            this.transferResults.push(pulled(result as ImportResult));
        }
    }

    /**
     * Return the link to an item of a transfer result, in the TIM that imported it.
     *
     * @param t Transfer result; its origin is empty for this TIM.
     * @param path Item path relative to the transferred folder.
     * @param url Item URL relative to the importing TIM, if the result has one.
     */
    transferUrl(t: TransferResult, path: string, url?: string): string {
        if (url?.startsWith("/")) {
            return t.origin + url;
        }
        return `${t.origin}/view/${[t.folder, path]
            .flatMap((part) => part.split("/"))
            .filter((part) => part)
            .map(encodeURIComponent)
            .join("/")}`;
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

    /**
     * Choose a ZIP file that was copied to the clipboard. The paste may be
     * anywhere on the page, also when the section is closed; it then opens,
     * so that the user sees the file. Any other paste works as usual.
     * @param event The paste.
     */
    @HostListener("document:paste", ["$event"])
    onPaste(event: ClipboardEvent) {
        const zip = Array.from(event.clipboardData?.files ?? []).find((f) =>
            f.name.toLowerCase().endsWith(".zip")
        );
        if (!zip || this.importing) {
            return;
        }
        event.preventDefault();
        this.file = zip;
        this.result = undefined;
        this.open = true;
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
        data.append("copy", String(this.asCopy));
        data.append("adopt", String(this.adopt && !this.asCopy));
        const response = await toPromise<ImportResult, AngularError>(
            this.http.post<ImportResult>(
                `/unzip/${itemglobals().curr_item.id}`,
                data
            )
        );
        this.importing = false;
        if (!response.ok) {
            await showMessageDialog(messageAsHtml(response.result.error.error));
            return;
        }
        this.result = response.result;
    }
}
