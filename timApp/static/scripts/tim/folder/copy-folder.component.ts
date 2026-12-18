import type {OnInit} from "@angular/core";
import {Component, Input} from "@angular/core";
import {showMessageDialog} from "tim/ui/showMessageDialog";
import {HttpClient} from "@angular/common/http";
import type {IFolder} from "tim/item/IItem";
import type {AngularError, Result} from "tim/util/utils";
import {toPromise} from "tim/util/utils";
import {itemglobals} from "tim/util/globals";

type PreviewList = {from: string; to: string}[];

interface CopyOptions {
    copy_active_rights: boolean;
    copy_expired_rights: boolean;
    stop_on_errors: boolean;
}

const DEFAULT_COPY_OPTIONS: CopyOptions = {
    copy_active_rights: true,
    copy_expired_rights: false,
    stop_on_errors: true,
};

interface ZipOptions {
    download_only: boolean;
}

const DEFAULT_ZIP_OPTIONS: ZipOptions = {
    download_only: true,
};

const COPY_HELP_ADDRESS: string = "/view/tim/TIM-ohjeet#hakemistonkopionti";

@Component({
    selector: "tim-copy-folder",
    template: `
        <form>
            <div  id="copy-top" *ngIf="copyFrom && sourcePath; else sourceNotGiven">
                <p i18n>You can copy all documents and folders from folder </p>
                <pre>{{ sourcePath }}</pre>
                <p i18n>to another folder.</p>
            </div>
            <ng-template #sourceNotGiven>
                <p id="copy-top" i18n>You can copy all documents and folders in this folder to another folder.</p>
            </ng-template>
            <p i18n>Copy options</p>
            <div class="cb-group">
                <div class="checkbox">
                    <label><input type="checkbox" name="copy-active-rights"
                                  [(ngModel)]="copyOptions.copy_active_rights"><ng-container i18n> Copy active access rights</ng-container></label>
                </div>
                <div class="checkbox">
                    <label><input type="checkbox" name="copy-expired-rights"
                                  [(ngModel)]="copyOptions.copy_expired_rights"><ng-container i18n> Copy expired access rights</ng-container></label>
                </div>
                <div class="checkbox">
                    <label><input type="checkbox" name="stop-errors" [(ngModel)]="copyOptions.stop_on_errors"><ng-container i18n> Stop
                        copying on errors</ng-container></label>
                </div>
            </div>
            <div class="form-group" timErrorState>
                <label for="destination" class="control-label" *ngIf="copyFolderPath != currentItem.path" i18n>Destination:</label>
                <label for="destination" class="control-label" *ngIf="copyFolderPath == currentItem.path" i18n="@@copyFolderDestinationChangeName">Destination (change the name to copy):</label>
                <input name="copyPath" class="form-control" timLocation id="destination" type="text" autocomplete="off"
                       [(ngModel)]="copyFolderPath" (ngModelChange)="onDestinationChanged()" #copyPath="ngModel">
                <tim-error-message></tim-error-message>
            </div>
            <p i18n>You can optionally enter a regular expression to exclude specific documents or folders from being copied.</p> 
            <p *ngIf="copyHelp"><ng-container i18n>For more information on copying see the </ng-container><a [href]="copyHelp"><ng-container i18n>help page</ng-container></a>.</p>
            <div class="form-group" timErrorState>
                <label for="exclude" class="control-label" i18n>Exclude documents/folders that match:</label>
                <input name="exclude" class="form-control" id="exclude" type="text" autocomplete="off"
                       [(ngModel)]="copyFolderExclude" (ngModelChange)="onExcludeChanged()">
                <tim-error-message></tim-error-message>
            </div>
            <div class="form-group">
                <button (click)="zipFolderPreview(copyFolderPath, copyFolderExclude)" class="timButton"
                        [disabled]="copyPath.invalid"
                        *ngIf="copyFolderPath == currentItem.path && copyingFolder == 'notcopying'" i18n>
                    Zip preview...
                </button>
                <button (click)="copyFolderPreview(copyFolderPath, copyFolderExclude)" class="timButton"
                        [disabled]="copyPath.invalid"
                        *ngIf="copyFolderPath != currentItem.path && copyingFolder == 'notcopying'" i18n>
                    Copy preview...
                </button>&nbsp;
                <button (click)="zipFolder(copyFolderPath, copyFolderExclude)" class="timButton"
                        *ngIf="copyingFolder == 'notcopying'" i18n>Zip folder
                </button>
                <label style="margin-left: 1em;" i18n-title
                    title="Include a local Python sync script (tim_sync.py) in the downloaded ZIP archive."
                >
                <input style="margin-right: 0.5em;"
                    type="checkbox"
                    name="packPythonScript"
                    [(ngModel)]="packPythonScript"
                >
                <span i18n>Pack python script</span>
                </label>
                <label style="margin-left: 1em;"  i18n-title
                    title="When enabled, the generated URL includes autozip=1 and starts ZIP download automatically when the page opens."
                >
                <input  style="margin-right: 0.5em;"
                    type="checkbox"
                    name="autozip"
                    [(ngModel)]="autoZip"
                    (ngModelChange)="updateUrlFromState()"
                >
                <span i18n>Autozip link</span>
                </label>
            </div> 
            <div class="panel panel-default" *ngIf="previewLength > 0">
                <div class="panel-heading" i18n>Exclude folder or document items</div>
                    <div class="panel-body">
                        <p i18n>These are the items that will be copied. Select the items you want to exclude from being copied.</p>
                    </div>
                <div class="scrollable-table">
                    <table class="table-responsive">
                        <table class="table table-hover">
                        <thead>
                            <tr>
                                <th><input type="checkbox" [checked]="allSelected()" (change)="toggleAll($event)"></th>
                                <th i18n="Column name for source folders|tableHeader">From</th>
                                <th></th>
                                <th i18n="Column name for target folders|tableHeader">To</th>
                            </tr>
                        </thead>
                        <tbody>
                            <tr *ngFor="let listItem of copyPreviewList" (click)="toggleItem(listItem)" [ngClass]="{'active text-muted': isSelected(listItem)}">
                                <td><input type="checkbox" [checked]="isSelected(listItem)" (click)="toggleItem(listItem); $event.stopPropagation()"></td>
                                <td><span [innerText]="listItem.from"></span></td>
                                <td><i class="glyphicon glyphicon-arrow-right"></i></td>
                                <td><span [innerText]="listItem.to"></span></td>
                            </tr>
                        </tbody>
                        </table>
                    </table>
                </div>
            </div>
            <p *ngIf="previewLength == 0 || allSelected()" i18n>Nothing would be copied.</p>
            <tim-alert severity="warning" *ngIf="destExists" i18n>
                The destination folder already exists. Make sure this is intended before copying.
            </tim-alert>
            <div>
                <button (click)="copyFolder(copyFolderPath, copyFolderExclude)" class="timButton"
                        *ngIf="copyFolderPath != currentItem.path &&
                         previewLength > 0 &&
                         copyingFolder == 'notcopying' " [disabled]="allSelected()" i18n>Copy
                </button>
            </div>
            <span *ngIf="copyingFolder == 'copying'"><tim-loading></tim-loading><ng-container i18n> Copying, this might take a while...</ng-container></span>
            <span *ngIf="copyingFolder == 'finished'">
                <ng-container i18n>Folder </ng-container>{{ currentItem.name }}<ng-container i18n> copied to </ng-container>
                <a href="/manage/{{ newFolder?.path }}" [innerText]="newFolder?.path"></a>.
            </span>
            <div *ngIf="copyErrors">
                <p i18n>The following errors occurred while copying:</p>
                <ul>
                    <li *ngFor="let e of copyErrors">{{ e }}</li>
                </ul>
            </div>
        </form>
    `,
    styleUrls: ["copy-folder.component.scss"],
})
export class CopyFolderComponent implements OnInit {
    copyingFolder: "notcopying" | "copying" | "finished";
    @Input() copyFrom?: string;
    @Input() copyTo?: string;
    currentItem: {name: string; path: string; id: number};
    copyPreviewList?: PreviewList;
    destExists?: boolean;
    copyFolderPath!: string;
    copyFolderExclude: string;
    newFolder?: IFolder;
    copyOptions: CopyOptions = {...DEFAULT_COPY_OPTIONS};
    zipOptions: ZipOptions = {...DEFAULT_ZIP_OPTIONS};
    copyErrors?: string[];
    sourcePath?: string;
    excludedItems: Set<string>;
    copyHelp: string = COPY_HELP_ADDRESS;
    autoZip = false;
    packPythonScript = false;

    constructor(private http: HttpClient) {
        this.copyingFolder = "notcopying";
        this.copyFolderExclude = "";
        this.currentItem = itemglobals().curr_item;
        this.excludedItems = new Set<string>();
    }

    get previewLength() {
        return this.copyPreviewList?.length ?? -1;
    }

    ngOnInit() {
        if (this.copyTo) {
            this.copyFolderPath = this.copyTo;
        } else {
            this.copyFolderPath = this.currentItem.path;
        }
        if (this.copyFrom) {
            // NOTE: fetchItemBasicInfo is not awaited here to avoid TS1308
            // The data will be available after the promise resolves
            this.fetchItemBasicInfo(this.copyFrom);
        }
        this.applyStateFromUrl();
    }

    onDestinationChanged() {
        this.copyPreviewList = undefined;
        this.destExists = undefined;
        this.copyErrors = undefined;
        this.updateUrlFromState();
    }

    private previewDebounce?: number;

    onExcludeChanged() {
        this.copyErrors = undefined;
        this.updateUrlFromState();

        if (this.copyingFolder !== "notcopying") {
            return;
        }

        if (this.previewDebounce) {
            window.clearTimeout(this.previewDebounce);
        }

        this.previewDebounce = window.setTimeout(() => {
            void this.previewFolder(
                this.copyFolderPath,
                this.copyFolderExclude
            );
        }, 250);
    }

    private scrollToPreviewPanel() {
        setTimeout(() => {
            document
                .getElementById("copy-top")
                ?.scrollIntoView({behavior: "smooth", block: "start"});
        }, 0);
    }

    private applyStateFromUrl() {
        const p = new URLSearchParams(window.location.search);
        const destination = p.get("destination");
        const excludeRe = p.get("excludeRe");
        const autozip = p.get("autozip") === "1";

        if (destination) {
            this.copyFolderPath = destination;
        }
        if (excludeRe !== null) {
            this.copyFolderExclude = excludeRe;
        }

        const base = `${this.currentItem.path}/`;
        const raw = p.get("excludeItems") ?? "";
        const items = raw ? raw.split(";") : [];

        this.excludedItems = new Set(
            items.map((x) =>
                x.startsWith(this.currentItem.path) ? x : `${base}${x}`
            )
        );

        this.autoZip = autozip;

        if (this.autoZip) {
            void this.zipFolder(this.copyFolderPath, this.copyFolderExclude);
        }

        const shouldOpenPreview =
            p.get("preview") === "1" ||
            excludeRe !== null ||
            items.length > 0 ||
            !!destination;

        if (shouldOpenPreview) {
            if (this.copyFolderPath === this.currentItem.path) {
                void this.zipFolderPreview(
                    this.copyFolderPath,
                    this.copyFolderExclude
                ).then(() => {
                    this.scrollToPreviewPanel();
                });
            } else {
                void this.copyFolderPreview(
                    this.copyFolderPath,
                    this.copyFolderExclude
                ).then(() => {
                    this.scrollToPreviewPanel();
                });
            }
        }
    }

    updateUrlFromState() {
        const p = new URLSearchParams(window.location.search);

        if (
            this.copyFolderPath &&
            this.copyFolderPath !== this.currentItem.path
        ) {
            p.set("destination", this.copyFolderPath);
        } else {
            p.delete("destination");
        }

        if (this.copyFolderExclude.trim().length > 0) {
            p.set("excludeRe", this.copyFolderExclude);
        } else {
            p.delete("excludeRe");
        }

        // Encode item safely, but keep "/" readable.
        p.delete("excludeItems");

        const qsBase = p.toString();
        const base = `${this.currentItem.path}/`;
        const prettyItems = [...this.excludedItems]
            .sort()
            .map((item) =>
                item.startsWith(base) ? item.substring(base.length) : item
            )
            .map((s) => encodeURIComponent(s).replace(/%2F/g, "/"))
            .join(";");

        const qs = [qsBase, prettyItems ? `excludeItems=${prettyItems}` : ""]
            .filter((x) => x.length > 0)
            .join("&");

        history.replaceState(
            null,
            "",
            qs ? `${window.location.pathname}?${qs}` : window.location.pathname
        );
    }

    async previewFolder(path: string, exclude: string) {
        if (path === this.currentItem.path) {
            await this.zipFolderPreview(path, exclude);
        } else {
            await this.copyFolderPreview(path, exclude);
        }
    }

    // fetchItemBasicInfo called from ngOnInit without await (avoids TS1308)
    // Returns void intentionally - caller must handle async result
    fetchItemBasicInfo(itemPath: string) {
        toPromise<
            {id: number; location: string; short_name: string},
            AngularError
        >(
            this.http.get<{id: number; location: string; short_name: string}>(
                `/itemInfo/${itemPath}`
            )
        )
            .then(
                (
                    result: Result<
                        {id: number; location: string; short_name: string},
                        AngularError
                    >
                ) => {
                    if (!result.ok) {
                        return;
                    }
                    this.currentItem = {
                        id: result.result.id,
                        name: result.result.short_name,
                        path: result.result.location,
                    };
                    this.sourcePath =
                        this.currentItem?.path + "/" + this.currentItem?.name;
                }
            )
            .catch((err) => {
                console.error("Failed to fetch item basic info:", err);
            });
    }

    // These async methods use await properly within async functions
    async copyFolderPreview(path: string, exclude: string) {
        this.copyingFolder = "notcopying";

        const result = await toPromise<
            {preview: PreviewList; dest_exists: boolean},
            AngularError
        >(
            this.http.post<{preview: PreviewList; dest_exists: boolean}>(
                `/copy/${this.currentItem.id}/preview`,
                {
                    destination: path,
                    exclude: exclude,
                }
            )
        );

        if (!result.ok) {
            await showMessageDialog(result.result.error.error);
            return;
        }

        this.copyPreviewList = result.result.preview;
        this.destExists = result.result.dest_exists;
    }

    async copyFolder(path: string, exclude: string) {
        this.copyingFolder = "copying";
        const excludingRe = this.makeRegularExpressionFromSet(
            this.excludedItems,
            exclude
        );

        const result = await toPromise<
            {new_folder?: IFolder; errors: string[]},
            AngularError
        >(
            this.http.post<{new_folder?: IFolder; errors: string[]}>(
                `/copy/${this.currentItem.id}`,
                {
                    destination: path,
                    exclude: excludingRe,
                    copy_options: this.copyOptions,
                }
            )
        );

        if (result.ok && result.result.errors.length == 0) {
            this.copyingFolder = "finished";
            this.copyPreviewList = undefined;
            this.destExists = undefined;
            this.newFolder = result.result.new_folder;
        } else {
            this.copyingFolder = "notcopying";
            if (!result.ok) {
                await showMessageDialog(result.result.error.error);
            } else {
                if (!this.copyOptions.stop_on_errors) {
                    this.copyingFolder = "finished";
                    this.newFolder = result.result.new_folder;
                }
                this.copyErrors = result.result.errors;
            }
        }
    }

    async zipFolderPreview(path: string, exclude: string) {
        this.copyingFolder = "notcopying";

        const result = await toPromise<
            {preview: PreviewList; dest_exists: boolean},
            AngularError
        >(
            this.http.post<{preview: PreviewList; dest_exists: boolean}>(
                `/zip/${this.currentItem.id}/preview`,
                {
                    destination: path,
                    exclude: exclude,
                }
            )
        );

        if (!result.ok) {
            await showMessageDialog(result.result.error.error);
            return;
        }

        this.copyPreviewList = result.result.preview;
        this.destExists = result.result.dest_exists;
    }

    async zipFolder(path: string, exclude: string) {
        this.copyingFolder = "copying";

        const excludingRe = this.makeRegularExpressionFromSet(
            this.excludedItems,
            exclude
        );

        const r = await toPromise<Blob, AngularError>(
            this.http.post(
                `/zip/${this.currentItem.id}`,
                {
                    destination: path,
                    exclude: excludingRe,
                    include_script: this.packPythonScript,
                },
                {responseType: "blob"}
            )
        );

        this.copyingFolder = "notcopying";

        if (r.ok && r.result.size > 0) {
            const url = window.URL.createObjectURL(r.result);
            const a = document.createElement("a");
            a.href = url;
            a.download = `${this.currentItem.name}.zip`;
            document.body.appendChild(a);
            a.click();
            document.body.removeChild(a);
            window.URL.revokeObjectURL(url);
        } else if (r.ok) {
            await showMessageDialog(
                "Folder zipped successfully, but no file content was returned."
            );
        } else {
            await showMessageDialog(
                "Failed to zip folder: " + r.result.error.error
            );
        }
    }

    private getSubFolders(path: string) {
        const splitPath = path.split("/");
        const subFolders = [];
        let current = "";
        for (let i = 0; i < splitPath.length - 1; i++) {
            current = current ? current + "/" + splitPath[i] : splitPath[i];
            subFolders.push(current);
        }
        // remove the root folder
        subFolders.shift();
        return subFolders;
    }

    toggleItem(item: {from: string; to: string}) {
        const path = item.from;
        if (this.excludedItems.has(path)) {
            this.excludedItems.delete(path);
            const subFolders = this.getSubFolders(path);
            subFolders.forEach((subFolderItem) => {
                this.excludedItems.delete(subFolderItem);
            });
        } else {
            this.excludedItems.add(path);
            // Any items that are children of this item are also excluded
            const childPrefix = `${path}/`;
            this.copyPreviewList?.forEach((previewItem) => {
                if (
                    previewItem.from === path ||
                    previewItem.from.startsWith(childPrefix)
                ) {
                    this.excludedItems.add(previewItem.from);
                }
            });
        }
        this.updateUrlFromState();
    }

    isSelected(item: {from: string; to: string}) {
        return this.excludedItems.has(item.from);
    }

    allSelected() {
        return this.excludedItems.size === this.copyPreviewList?.length;
    }

    toggleAll(event: Event) {
        const checked = (event.target as HTMLInputElement).checked;
        if (checked) {
            this.copyPreviewList?.forEach((item) => {
                this.excludedItems.add(item.from);
            });
        } else {
            this.excludedItems.clear();
        }
        this.updateUrlFromState();
    }

    makeRegularExpressionFromSet(names: Set<string>, expression: string) {
        const escapedCharacters = /[\-\[\]\/{}.()*+?\\^$|]/g;
        for (const item of names) {
            const escapedItem = item.replace(escapedCharacters, "\\$&");
            expression = expression + "|^" + escapedItem + "$";
        }
        return expression.startsWith("|")
            ? expression.substring(1)
            : expression;
    }
}
