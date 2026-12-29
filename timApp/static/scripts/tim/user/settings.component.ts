import {HttpClient, HttpClientModule} from "@angular/common/http";
import type {
    AfterViewInit,
    ApplicationRef,
    DoBootstrap,
    DoCheck,
} from "@angular/core";
import {
    ChangeDetectorRef,
    Component,
    Input,
    NgModule,
    QueryList,
    ViewChild,
    ViewChildren,
} from "@angular/core";
import {showMessageDialog} from "tim/ui/showMessageDialog";
import {showAddContactDialog} from "tim/user/showAddContactDialog";
import {showAddAPIKeyDialog} from "tim/user/showAddAPIDialog";
import {Channel} from "tim/messaging/listOptionTypes";
import {TimUtilityModule} from "tim/ui/tim-utility.module";
import {createDowngradedModule, doDowngrade} from "tim/downgrade";
import {platformBrowserDynamic} from "@angular/platform-browser-dynamic";
import {BrowserModule} from "@angular/platform-browser";
import {FormsModule} from "@angular/forms";
import {CommonModule} from "@angular/common";
import {TooltipModule} from "ngx-bootstrap/tooltip";
import {TabsetComponent, TabsModule} from "ngx-bootstrap/tabs";
import type {DndDropEvent} from "ngx-drag-drop";
import {DndModule} from "ngx-drag-drop";
import {polyfill} from "mobile-drag-drop";
import {scrollBehaviourDragImageTranslateOverride} from "mobile-drag-drop/scroll-behaviour";
import {ProgressbarModule} from "ngx-bootstrap/progressbar";
import type {ConsentType} from "tim/ui/consent";
import type {INotification, ISettings} from "tim/util/globals";
import {NotificationType, settingsglobals} from "tim/util/globals";
import type {IOkResponse} from "tim/util/utils";
import {isIOS, replaceStyle, timeout, to2, toPromise} from "tim/util/utils";
import type {DocumentOrFolder, ITranslatorUsage} from "tim/item/IItem";
import type {IFullUser, IUserApiKey, IUserContact} from "tim/user/IUser";
import {ContactOrigin} from "tim/user/IUser";
import type {TimTable} from "tim/plugin/timTable/tim-table.component";
import {
    TimTableComponent,
    TimTableModule,
} from "tim/plugin/timTable/tim-table.component";
import {ParMenuHandlePosition} from "tim/document/editing/editing";
import {notifyUserPrefsChanged} from "tim/sidebarmenu/tabs/settings-tab.component";

@Component({
    selector: "settings-button-panel",
    template: `
        <tim-loading *ngIf="saving"></tim-loading>
        <button class="timButton" [disabled]="saving" (click)="save()" i18n>Save changes</button>
        <ng-content></ng-content>
    `,
    styleUrls: ["settings-button-panel.component.scss"],
})
export class SettingsButtonPanelComponent {
    saving = false;
    @Input() saved?: () => Promise<unknown>;
    @Input() reloadAfterSave = false;

    async save() {
        this.saving = true;
        await this.saved?.();
        this.saving = false;
        if (this.reloadAfterSave) {
            location.reload();
        }
    }
}

const EDITABLE_CONTACT_CHANNELS: Partial<Record<Channel, string>> = {
    [Channel.EMAIL]: $localize`Emails`,
};

interface ContactOriginInfo {
    bgColor: string;
    textColor: string;
    name: string;
}

const CONTACT_ORIGINS: Partial<Record<ContactOrigin, ContactOriginInfo>> = {
    [ContactOrigin.Haka]: {
        bgColor: "#9A0052",
        textColor: "#FFFFFF",
        name: "HAKA",
    },
    [ContactOrigin.Sisu]: {
        bgColor: "#3D3D3D",
        textColor: "#FFFFFF",
        name: "SISU",
    },
};

const STYLE_TABLE_HEADERS = [
    "docId",
    $localize`Style`,
    $localize`Description`,
    $localize`Type`,
];

const HIDDEN_COLUMNS_OFFICIAL_USERS = [0];
const HIDDEN_COLUMNS_OFFICIAL_ONLY = [0, 3];
type SettingsWithStylePath = ISettings & {style_path?: string};

interface PersonalApiKey {
    id: number;
    name: string;
    prefix: string;
    created: string;
    scope: string;
    // What the key may be used for in its scope, such as a folder; empty
    // for a key made before keys had one, which works nowhere.
    target: string;
    // The TIM where a borrowed key was made, which tells its target; null
    // for a key made or copied here.
    origin: string | null;
    // A disabled key is refused until it is enabled again.
    enabled: boolean;
}

/**
 * Read the fields of a key text from "Copy to another TIM", to show them
 * before the key is added; the server checks the text.
 *
 * @param text Pasted text, label:base64url(JSON).
 * @returns The fields, or undefined if the text cannot be read.
 */
function decodeCopiedKey(
    text: string
): {name: string; owner: string; target: string; origin: string} | undefined {
    const encoded = text.replace(/\s/g, "").split(":").pop() ?? "";
    try {
        const base64 = encoded.replace(/-/g, "+").replace(/_/g, "/");
        const bytes = Uint8Array.from(atob(base64), (c) => c.charCodeAt(0));
        const data: unknown = JSON.parse(new TextDecoder().decode(bytes));
        if (typeof data !== "object" || data === null) {
            return undefined;
        }
        const d = data as Record<string, unknown>;
        const field = (name: string): string => {
            const value = d[name];
            return typeof value === "string" ? value : "?";
        };
        return {
            name: field("name"),
            owner: field("owner"),
            target: field("target").split(",").join(", "),
            origin: field("origin"),
        };
    } catch {
        return undefined;
    }
}

// A use of personal API keys, which tells what its target is.
interface PersonalApiKeyScope {
    name: string;
    title: string;
    targetLabel: string;
    targetHelp: string;
}

interface PersonalApiKeys {
    keys: PersonalApiKey[];
    scopes: PersonalApiKeyScope[];
    minPinLength: number;
    maxPinLength: number;
    maxNameLength: number;
}

interface StyleDocumentInfo {
    docId: number;
    name?: string;
    path: string;
    description?: string;
    type?: string;
}

interface GroupedNotification {
    item: DocumentOrFolder;
    notificationTypes: Set<NotificationType>;
}

type StyleDocumentInfoAll = Required<StyleDocumentInfo>;

/**
 * Selection type for styles.
 */
type StyleSelectionType =
    /**
     *  Active style, these styles are always active when a user selects them.
     */
    | "active"
    /**
     * Quick select style, these styles are available in the quick select menu.
     */
    | "quick";

// TODO: Figure out why this requires manual cdr.detectChanges() in many places
@Component({
    selector: "tim-settings",
    template: `
        <h1 i18n>TIM settings</h1>
        <div class="form">
            <bootstrap-form-panel [disabled]="saving" title="Preferred language" i18n-title anchorId="prefs_language"
                                  [showHeadingAnchors]="true">
                <div class="flex cl">
                    <tim-language-selector [(language)]="settings.language"></tim-language-selector>
                    <settings-button-panel [saved]="submit" [reloadAfterSave]="true"></settings-button-panel>
                </div>
            </bootstrap-form-panel>
            <bootstrap-form-panel [disabled]="saving" title="Styles" i18n-title anchorId="prefs_styles"
                                  [showHeadingAnchors]="true">
                <tim-alert *ngIf="styleError">
                    <strong>{{ styleError.title }}</strong>
                    <p>{{ styleError.message }}</p>
                </tim-alert>
                <tabset #stylesTabs>
                    <tab heading="Selected styles" i18n-heading>
                        <div class="info-box">
                            <p i18n>
                                Styles that you currently use are listed here.
                                You can review and remove styles that you use.
                            </p>
                            <p i18n>
                                You can also reorder styles by dragging them in the list below.
                                Reordering the styles will change their priority which might affect the final generated
                                theme for TIM.
                            </p>
                        </div>
                        <div class="style-loader" *ngIf="currentStyles === undefined">
                            <tim-loading></tim-loading>
                            <ng-container i18n>Loading active styles, please wait</ng-container>
                        </div>
                        <ng-container *ngIf="currentStyles !== undefined">
                            <div class="info-box" *ngIf="currentStyles.length == 0">
                                <small i18n>
                                    You have no styles selected. You can add styles via the <a
                                        (click)="changeStyleTab(1)">Available styles</a> tab.
                                </small>
                            </div>
                            <div *ngIf="currentStyles.length > 0" class="current-styles" [dndDropzone]="['userStyle']"
                                 [dndEffectAllowed]="'move'"
                                 (dndDrop)="onStyleDrop($event, 'active')">
                                <div class="drag-placeholder" dndPlaceholderRef></div>
                                <div *ngFor="let style of currentStyles"
                                     [dndDraggable]="style.docId"
                                     [dndEffectAllowed]="'move'"
                                     [dndDisableDragIf]="saving"
                                     dndType="userStyle">
                                    <i class="glyphicon glyphicon-sort sort-handle" [class.disabled]="saving"
                                       dndHandle></i>
                                    <div class="style-info">
                                        <h4>
                                            <a class="style-header" href="/view/{{style.path}}">{{ style.name }}</a>
                                            <span *ngIf="style.type == 'official'" class="label label-primary" i18n>Official</span>
                                            <span *ngIf="style.type == 'deleted'" class="label label-default" i18n>Deleted</span>
                                        </h4>
                                        <p class="style-description">{{ style.description }}</p>
                                    </div>
                                    <div class="style-actions">
                                        <button class="btn btn-danger" title="Delete style"
                                                (click)="deleteSelectedStyle(style, 'active')" i18n-title>
                                            <i class="glyphicon glyphicon-trash"></i>
                                        </button>
                                    </div>
                                </div>
                            </div>
                        </ng-container>
                    </tab>
                    <tab heading="Quick select styles" i18n-heading>
                        <div class="info-box">
                            <p i18n>
                                Styles that are available in the Quick select menu (in the Settings menu on the left of
                                the page) are listed here.
                                You can review and remove styles that you use.
                            </p>
                            <p i18n>
                                You can also reorder styles by dragging them in the list below.
                            </p>
                        </div>
                        <div class="style-loader" *ngIf="currentQuickStyles === undefined">
                            <tim-loading></tim-loading>
                            <ng-container i18n>Loading active styles, please wait</ng-container>
                        </div>
                        <ng-container *ngIf="currentQuickStyles !== undefined">
                            <div class="info-box" *ngIf="currentQuickStyles.length == 0">
                                <small i18n>
                                    You have no quick styles selected. You can add styles via the <a
                                        (click)="changeStyleTab(1)">Available styles</a> tab.
                                </small>
                            </div>
                            <div *ngIf="currentQuickStyles.length > 0" class="current-styles"
                                 [dndDropzone]="['userStyle']"
                                 [dndEffectAllowed]="'move'"
                                 (dndDrop)="onStyleDrop($event, 'quick')">
                                <div class="drag-placeholder" dndPlaceholderRef></div>
                                <div *ngFor="let style of currentQuickStyles"
                                     [dndDraggable]="style.docId"
                                     [dndEffectAllowed]="'move'"
                                     [dndDisableDragIf]="saving"
                                     dndType="userStyle">
                                    <i class="glyphicon glyphicon-sort sort-handle" [class.disabled]="saving"
                                       dndHandle></i>
                                    <div class="style-info">
                                        <h4>
                                            <a class="style-header" href="/view/{{style.path}}">{{ style.name }}</a>
                                            <span *ngIf="style.type == 'official'" class="label label-primary" i18n>Official</span>
                                            <span *ngIf="style.type == 'deleted'" class="label label-default" i18n>Deleted</span>
                                        </h4>
                                        <p class="style-description">{{ style.description }}</p>
                                    </div>
                                    <div class="style-actions">
                                        <button class="btn btn-danger" title="Delete style"
                                                (click)="deleteSelectedStyle(style, 'quick')" i18n-title>
                                            <i class="glyphicon glyphicon-trash"></i>
                                        </button>
                                    </div>
                                </div>
                            </div>
                        </ng-container>
                    </tab>
                    <tab heading="Available styles" #availableTab="tab" (selectTab)="reloadStyleTable()"
                         (deselect)="resetSelectedStyles()" i18n-heading>
                        <div class="info-box">
                            <p i18n>
                                The table below lists all styles available on TIM.
                                You can preview and add new styles using the table below.
                            </p>
                            <ul>
                                <li i18n><strong>Official styles</strong> are maintained and supported by TIM
                                    maintainers.
                                </li>
                                <li i18n><strong>User-made styles</strong> are made and maintained by TIM's users. For
                                    more information, see <a href="/view/tim/ohjeita/styles">style authoring guide</a>.
                                </li>
                            </ul>
                            <p i18n>To remove styles or edit their ordering, use the <a (click)="changeStyleTab(0)">Selected
                                styles</a> tab.</p>
                            <p i18n><strong>Note:</strong> Your current styles will be temporarily disabled while
                                previewing.</p>
                        </div>
                        <div class="style-loader" *ngIf="tableData.table.rows === undefined">
                            <tim-loading></tim-loading>
                            <ng-container i18n>Loading available styles, please wait</ng-container>
                        </div>
                        <ng-container *ngIf="tableData.table.rows !== undefined">
                            <div class="info-box" *ngIf="tableData.table.rows.length == 0">
                                <small i18n>
                                    No styles available.
                                </small>
                            </div>
                            <ng-container *ngIf="tableData.table.rows.length > 0">
                                <div class="checkbox">
                                    <label>
                                        <input type="checkbox" id="style-show-user-made" name="style-show-user-made"
                                               [ngModel]="showUserStyles"
                                               (ngModelChange)="changeUserStyleVisibility($event)">
                                        <ng-container i18n>Show user-made styles</ng-container>
                                    </label>
                                </div>
                                <tim-table class="style-listing" *ngIf="availableTab.active"
                                           [data]="tableData"></tim-table>
                                <div class="button-panel">
                                    <button class="timButton" [disabled]="!cbCount"
                                            (click)="addSelectedStylesTo('active')"
                                            i18n>
                                        Add to Selected styles
                                    </button>
                                    <button class="timButton" [disabled]="!cbCount"
                                            (click)="addSelectedStylesTo('quick')"
                                            i18n>
                                        Add to Quick select
                                    </button>
                                    <button class="timButton" [disabled]="!cbCount" (click)="resetSelectedStyles()"
                                            i18n>
                                        Clear preview
                                    </button>
                                </div>
                            </ng-container>
                        </ng-container>
                    </tab>
                    <tab heading="Custom CSS" i18n-heading>
                        <div class="info-box">
                            <p i18n>
                                You can define your personal custom styles using CSS.
                                The styles are applied to all TIM pages and all devices you use.
                            </p>
                            <p i18n>
                                For extended styling using SCSS, refer to <a href="/view/tim/ohjeita/styles">style
                                authoring guide</a>.
                            </p>
                        </div>
                        <div class="form-group">
                            <label for="custom_css" i18n>Custom CSS</label>
                            <textarea id="custom_css" name="custom_css" class="form-control"
                                      [(ngModel)]="settings.custom_css"></textarea>
                        </div>
                        <settings-button-panel [saved]="submit">
                            <button class="btn btn-default" (click)="addPrintSettings()" i18n>Add Print Settings
                            </button>
                        </settings-button-panel>
                    </tab>
                </tabset>
                <div class="style-loader" *ngIf="loadingUserStyle">
                    <tim-loading></tim-loading>
                    <ng-container i18n>Compiling style, please wait</ng-container>
                </div>
            </bootstrap-form-panel>
            <bootstrap-form-panel [disabled]="saving" title="Editor" i18n-title anchorId="prefs_editor"
                                  [showHeadingAnchors]="true">
                <div class="checkbox">
                    <label>
                        <input type="checkbox" name="use_document_word_list"
                               [(ngModel)]="settings.use_document_word_list">
                        <ng-container i18n>Use words from the document in ACE editor autocomplete</ng-container>
                    </label>
                </div>
                <label>
                    <ng-container i18n>ACE editor additional word list for autocomplete (1 word per line)</ng-container>
                    <textarea rows="15" class="form-control" name="word_list"
                              [(ngModel)]="settings.word_list"></textarea>
                </label>
                <settings-button-panel [saved]="submit"></settings-button-panel>
            </bootstrap-form-panel>
            <bootstrap-form-panel [disabled]="saving" title="Notifications" i18n-title anchorId="prefs_notifications"
                                  [showHeadingAnchors]="true">
                <h4 i18n>Subscribed items</h4>
                <p *ngIf="notifications.length > 0" i18n>You get emails from the following documents and folders:</p>
                <p *ngIf="notifications.length === 0" i18n>You haven't subscribed to any documents or folders.</p>
                <ul>
                    <li *ngFor="let n of notifications">
                        <a href="/manage/{{n.item.path}}">
                            <span *ngIf="n.item.isFolder" class="glyphicon glyphicon-folder-open"></span>
                            {{ n.item.title }}</a>
                        <i *ngIf="isDocModify(n)"
                           class="notification-icon glyphicon glyphicon-pencil"
                           title="Document modifications" i18n-title></i>
                        <i *ngIf="isCommentAdd(n)"
                           class="notification-icon glyphicon glyphicon-send"
                           title="New comments" i18n-title></i>
                        <i *ngIf="isCommentModify(n)"
                           class="notification-icon glyphicon glyphicon-comment"
                           title="Comment modifications" i18n-title></i>
                        <i *ngIf="isAnswerAdd(n)"
                           class="notification-icon glyphicon glyphicon-open-file"
                           title="Answer posts" i18n-title></i>
                        <i *ngIf="isAnnotationAdd(n)"
                           class="notification-icon glyphicon glyphicon-send"
                           title="New velps" i18n-title></i>
                        <i *ngIf="isAnnotationModify(n)"
                           class="notification-icon glyphicon glyphicon-comment"
                           title="Velp modifications" i18n-title></i>
                    </li>
                </ul>
                <button (click)="getAllNotifications()"
                        class="timButton"
                        *ngIf="showGetAllNotifications()" i18n>
                    Show all
                </button>
                <h4 i18n>Exclusion list</h4>
                <p i18n>
                    Sometimes you may want to subscribe to emails from a folder but exclude some documents within it.
                    Using the list below you can specify which folders and documents should be excluded from your email
                    subscriptions.
                </p>
                <p i18n>Type one regular expression per line that should match any part of the path of the folder or
                    document,
                    e.g. <code>/ht/</code> would match any path with <code>/ht/</code> in it.</p>
                <div class="form-group">
        <textarea class="form-control" name="email_exclude" rows="5" [(ngModel)]="settings.email_exclude">
        </textarea>
                </div>
                <settings-button-panel [saved]="submit"></settings-button-panel>
            </bootstrap-form-panel>
            <bootstrap-form-panel [disabled]="saving" title="Menus" i18n-title anchorId="prefs_menus"
                                  [showHeadingAnchors]="true">
                <div class="form-view">
                    <label for="max-toc-size" class="input-group-label" i18n>
                        Collapse document index with more than
                    </label>
                    <div class="form-item">
                        <div class="input-group">
                            <input type="number" name="max_uncollapsed_toc_items" min="0" class="form-control"
                                   id="max-toc-size" placeholder="40 (default)" i18n-placeholder
                                   [(ngModel)]="settings.max_uncollapsed_toc_items">
                            <span class="input-group-addon" i18n>items</span>
                        </div>
                        <button class="timButton" (click)="settings.max_uncollapsed_toc_items = null" i18n>
                            Clear
                        </button>
                    </div>
                    
                    <span i18n>Header menu (Navigation bar)</span>
                    <div>
                        <div class="checkbox">
                            <label>
                                <input type="checkbox" name="header_menu_default_visibility"
                                       [(ngModel)]="settings.always_show_header_menu"
                                       [disabled]="saving">
                                <ng-container i18n>Always show navigation bar (unless overridden in document settings)</ng-container>
                            </label>
                        </div>
                    </div>
                    <span i18n>Opening settings</span>
                    <div>
                        <div class="checkbox">
                            <label>
                                <input type="checkbox" name="disable_menu_hover"
                                       [(ngModel)]="settings.disable_menu_hover"
                                       [disabled]="saving">
                                <ng-container i18n>Disable opening menus with mouse hover</ng-container>
                            </label>
                        </div>
                        <div class="checkbox">
                            <label>
                                <input type="checkbox" name="remember_last_sidebar_menu_tab"
                                       [(ngModel)]="settings.remember_last_sidebar_menu_tab"
                                       [disabled]="saving">
                                <ng-container i18n>Side bar menu: remember the last selected tab</ng-container>
                            </label>
                        </div>
                        <div class="checkbox">
                            <label>
                                <input type="checkbox" name="remember_last_sidebar_menu_state"
                                       [(ngModel)]="settings.remember_last_sidebar_menu_state"
                                       [disabled]="saving">
                                <ng-container i18n>Side bar menu: remember the last open state</ng-container>
                            </label>
                        </div>
                    </div>
                    <label for="par-menu-position" i18n>Paragraph menu position</label>
                    <div class="select-option" id="par-menu-pos-option">
                        <div>
                            <select [(ngModel)]="settings.parmenu_position" id="par-menu-position">
                                <option [ngValue]="ParMenuHandlePosition.Left">
                                    <ng-container i18n>Left</ng-container>
                                </option>
                                <!-- Current default setting is on the right of the paragraph -->
                                <option [ngValue]="ParMenuHandlePosition.Right">
                                    <ng-container i18n>Right</ng-container>
                                </option>
                            </select>
                        </div>
                        <span style="padding-left: 1em;" [ngSwitch]="settings.parmenu_position">
                            <ng-container *ngSwitchCase="ParMenuHandlePosition.Left" i18n>
                                Left of the active paragraph, marked with a vertical blue bar.</ng-container> 
                            <ng-container *ngSwitchCase="ParMenuHandlePosition.Right" i18n>
                                Right of the active paragraph, marked with a pencil icon.</ng-container>
                        </span>
                    </div>
                </div>
                <settings-button-panel [saved]="submit"></settings-button-panel>
            </bootstrap-form-panel>
            <bootstrap-form-panel [disabled]="saving" title="Other settings" i18n-title anchorId="prefs_misc"
                                  [showHeadingAnchors]="true">
                <div class="checkbox" id="othersettings">
                    <label>
                    <input type="checkbox" name="auto_mark_all_read" [(ngModel)]="settings.auto_mark_all_read"
                           [disabled]="saving">
                    <ng-container i18n>Automatically mark document as read when opening it for the first time
                    </ng-container>
                    </label>
                </div>
                <div class="checkbox"  id="othersettings_badges">
                    <label>
                    <input type="checkbox" name="display_dir_list_badges" [(ngModel)]="settings.display_dir_list_badges"
                           [disabled]="saving">
                    <ng-container i18n>Directory listing: Display access badges for folder items.
                    </ng-container>
                    </label>
                </div>
                <div class="checkbox" id="othersettings_tags">
                    <label>
                    <input type="checkbox" name="display_dir_list_tags" [(ngModel)]="settings.display_dir_list_tags"
                           [disabled]="saving">
                    <ng-container i18n>Directory listing: Display document tags for folder items.
                    </ng-container>
                    </label>
                </div>
                <settings-button-panel [saved]="submit">
                    <button class="btn btn-default" (click)="clearLocalStorage()" i18n>Clear local settings storage
                    </button>
                    <span *ngIf="storageClear" i18n>Local storage cleared.</span>
                </settings-button-panel>
            </bootstrap-form-panel>
            <bootstrap-form-panel [disabled]="saving" title="Your account information" i18n-title
                                  anchorId="prefs_account" [showHeadingAnchors]="true">
                <div class="account-info">
                    <label for="account-name" i18n>Username</label>
                    <div><input id="account-name" class="form-control" type="text" [value]="user.name" disabled>
                    </div>
                    <label for="account-id" i18n>Account ID</label>
                    <div><input id="account-id" class="form-control" type="text" [value]="user.id" disabled></div>
                    <label for="account-real-name" i18n>Full name</label>
                    <div><input id="account-real-name" class="form-control" type="text" [value]="user.real_name"
                                disabled></div>
                    <label for="account-email-primary" i18n>Primary email</label>
                    <div>
                        <select id="account-email-primary" name="primary-email-select" class="form-control"
                                [(ngModel)]="primaryEmail">
                            <ng-container *ngFor="let contact of userEmailContacts">
                                <option *ngIf="contact.verified"
                                        [ngValue]="contact">{{ contact.contact }}
                                </option>
                            </ng-container>
                        </select>
                        <div class="small">
                            <strong class="text-success" *ngIf="primaryChangeVerificationSent" i18n>
                                A verification email was sent to the current primary email.
                            </strong>
                            <p i18n>
                                Primary email is used to send you notifications and message list messages.
                            </p>
                            <p *ngIf="contactOrigins[primaryEmail.origin]; let originInfo" i18n>
                                This email is managed by <strong
                                    [style.color]="originInfo.bgColor">{{ originInfo.name }}</strong>.
                                The address will be automatically updated by the system.
                            </p>
                        </div>
                    </div>
                    <ng-container *ngFor="let entry of userContactEntries">
                        <span class="form-label">{{ channelNames[entry[0]] }}</span>
                        <div class="contact-collection">
                            <div class="contact-info" *ngFor="let contact of entry[1]">
                                <input type="text" class="form-control" [value]="contact.contact" disabled>
                                <span title="You will receive any TIM mail to this address." i18n-title
                                      *ngIf="contact.primary"
                                      class="primary-badge" i18n>Primary</span>
                                <span *ngIf="contactOrigins[contact.origin]; let originInfo"
                                      title="This email is managed by {{originInfo.name}}. You cannot delete managed contacts yourself."
                                      i18n-title
                                      [style.backgroundColor]="originInfo.bgColor"
                                      [style.color]="originInfo.textColor">{{ originInfo.name }}</span>
                                <span title="This email is verified to be owned by you." i18n-title
                                      *ngIf="contact.verified"
                                      class="verified-badge" i18n>Verified</span>
                                <button *ngIf="!contact.verified" class="btn btn-default"
                                        (click)="resendVerification(contact)"
                                        [disabled]="verificationSentSet.has(contact)">
                                    <ng-container
                                            *ngIf="!verificationSentSet.has(contact); else verificationSentMessage"
                                            i18n>
                                        Resend verification
                                    </ng-container>
                                    <ng-template #verificationSentMessage i18n>
                                        Verification sent!
                                    </ng-template>
                                </button>
                                <button class="btn btn-danger" type="button"
                                        [disabled]="!canRemoveContact(contact)"
                                        (click)="deleteContact(contact)">
                                    <i class="glyphicon glyphicon-trash"></i>
                                </button>
                            </div>
                        </div>
                    </ng-container>
                    <ng-container>
                        <span class="form-label">
                            <ng-container i18n>Machine translator API Keys</ng-container>
                            <a href="https://tim.jyu.fi/view/tim/ohjeita/dokumenttien-konekaantaminen/en-GB#adding-a-translator-authentication-key">
                                <span class="glyphicon glyphicon-question-sign" style="margin-left: 0.2em;"
                                      title="Help with machine translation setup" i18n-title></span>
                            </a>
                        </span>
                        <div class="contact-collection">
                            <div class="contact-info" *ngFor="let APIkey of userAPIKeys">
                                <input type="text" class="form-control" [value]="APIkey.APIkey" disabled>
                                <input type="text" class="form-control buttonBorder" [value]="APIkey.translator"
                                       disabled>
                                <div *ngIf="APIkey.quotaChecked" class="stacked quotaProgressBar">
                                    <progressbar tooltip="{{APIkey.usedQuota}} / {{APIkey.availableQuota}}"
                                                 [value]="APIkey.usedQuota" [max]="APIkey.availableQuota"></progressbar>
                                </div>
                                <button *ngIf="!APIkey.quotaChecked" class="btn" type="button"
                                        (click)="checkQuota(APIkey)" i18n>
                                    Check key's quota
                                </button>
                                <button *ngIf="APIkey.quotaChecked" class="btn" type="button"
                                        (click)="checkQuota(APIkey)">
                                    <i class="glyphicon glyphicon-refresh"></i>
                                </button>
                                <button class="btn btn-danger" type="button"
                                        (click)="deleteKey(APIkey)">
                                    <i class="glyphicon glyphicon-trash"></i>
                                </button>
                            </div>
                        </div>
                    </ng-container>
                </div>
                <settings-button-panel [saved]="saveUserAccountInfo">
                    <button class="timButton" (click)="openContactInfoDialog()" i18n>Add new contact</button>
                    <button class="timButton" (click)="openAPIKeyDialog()" i18n>Add new API key</button>
                </settings-button-panel>
            </bootstrap-form-panel>
            <bootstrap-form-panel title="Personal TIM API keys" i18n-title="@@personalApiKeysTitle"
                                  anchorId="prefs_personalApiKeys" [showHeadingAnchors]="true"
                                  [collapsible]="true" [open]="personalKeysOpen"
                                  (openChange)="onPersonalKeysToggle($event)">
                <p i18n="@@personalApiKeysZipTransfer">These keys can be used for ZIP push and pull in the key's folder and its subfolders, with the key owner's normal permissions. Keep the key and PIN secret.</p>
                <ng-container *ngIf="personalKeys as keyInfo">
                    <p *ngIf="keyInfo.keys.length === 0" i18n="@@personalApiKeysEmpty">You have no personal TIM API keys.</p>
                    <p *ngIf="keyInfo.keys.length && !createdPersonalKey" i18n="@@personalApiKeysRenameHelp">Select a key to edit its name and folders. A change applies only on this TIM; copies of the key on other TIMs keep their folders.</p>
                    <div class="personal-key-list" *ngIf="keyInfo.keys.length">
                        <ng-container *ngFor="let key of keyInfo.keys">
                            <button class="btn btn-link personal-key-name" type="button"
                                    [class.personal-key-disabled]="!key.enabled"
                                    [disabled]="personalKeyBusy || !!createdPersonalKey"
                                    (click)="editPersonalKey(key)">{{key.id}} - {{key.name}} ({{key.prefix}}…, <ng-container *ngIf="key.target">{{key.target}}</ng-container><ng-container *ngIf="!key.target" i18n="@@personalApiKeysNoTarget">no target, does not work</ng-container><ng-container *ngIf="key.origin">, <ng-container i18n="@@personalApiKeysBorrowed">borrowed from {{key.origin}}</ng-container></ng-container>, {{key.created | date:'short'}})<ng-container *ngIf="!key.enabled"> – <ng-container i18n="@@personalApiKeysDisabled">disabled</ng-container></ng-container></button>
                            <button class="btn btn-default btn-xs" type="button" [disabled]="personalKeyBusy"
                                    (click)="exportPersonalKey(key)"
                                    aria-label="Copy to another TIM" i18n-aria-label="@@personalApiKeysExport"
                                    title="Copy to another TIM: gives a text that adds the same key to another TIM"
                                    i18n-title="@@personalApiKeysExportTitle"><i class="glyphicon glyphicon-duplicate"></i></button>
                            <label class="personal-key-enabled"
                                   title="A disabled key is refused until you enable it again. TIMs that borrow the key follow in about 10 minutes; disable other copies of the key on their own TIMs."
                                   i18n-title="@@personalApiKeysEnabledTitle">
                                <input type="checkbox" [checked]="key.enabled" [disabled]="personalKeyBusy"
                                       (change)="enablePersonalKey(key, $event)">
                                <ng-container i18n="@@personalApiKeysEnabled">Enabled</ng-container>
                            </label>
                            <button class="btn btn-danger btn-xs" type="button" [disabled]="personalKeyBusy"
                                    (click)="deletePersonalKey(key)" aria-label="Delete"
                                    i18n-aria-label="@@personalApiKeysDelete" title="Delete"
                                    i18n-title="@@personalApiKeysDelete"><i class="glyphicon glyphicon-trash"></i></button>
                        </ng-container>
                    </div>
                    <div *ngIf="exportedPersonalKey" class="alert alert-info">
                        <p i18n="@@personalApiKeysExportHelp">On the other TIM, paste this text in Settings, Personal TIM API keys, Add a key from another TIM. The key then works there with the same PIN. The text does not contain the key itself, but keep it to yourself.</p>
                        <p *ngIf="exportedPersonalKeyCopied" i18n="@@personalApiKeysExportCopied">The text was copied to the clipboard.</p>
                        <textarea class="form-control" readonly rows="3">{{exportedPersonalKey}}</textarea>
                        <button class="timButton" type="button"
                                (click)="closeExportedPersonalKey()"
                                i18n="@@personalApiKeysExportClose">Close</button>
                    </div>
                    <div *ngIf="createdPersonalKey" class="alert alert-warning">
                        <p i18n="@@personalApiKeysCopy">Copy this key now. It cannot be shown again. Keep your PIN separately.</p>
                        <input class="form-control" readonly [value]="createdPersonalKey">
                        <p *ngIf="personalKeyCopyError" i18n="@@personalApiKeysCopyError">Could not copy the key. Copy it manually before closing.</p>
                        <div class="personal-key-buttons">
                            <button class="timButton" type="button" [disabled]="personalKeyBusy"
                                    (click)="copyPersonalKey()" i18n="@@personalApiKeysCopyButton">Copy and close</button>
                            <button *ngIf="createdPersonalKeyTransfer as transfer" class="timButton" type="button"
                                    [disabled]="personalKeyBusy" (click)="copyPersonalKey(transfer)"
                                    i18n="@@personalApiKeysCopyTransferButton">Copy for a transfer and close</button>
                            <button *ngIf="personalKeyCopyError" class="timButton" type="button"
                                    (click)="closeCreatedPersonalKey()"
                                    i18n="@@personalApiKeysDone">Done</button>
                        </div>
                        <p *ngIf="createdPersonalKeyTransfer" i18n="@@personalApiKeysCopyTransferHelp">Copies the address of the folder, your username and the key as one text. Paste it as the address in tim_sync --setup or in the TIM to TIM transfer of the manage page; then the other fields are filled in and only the PIN must be typed.</p>
                    </div>
                    <div *ngIf="!createdPersonalKey">
                        <div class="form-group" [class.has-error]="personalKeyFormStarted && personalKeyNameMissing">
                            <label for="personal-api-key-name" class="control-label" i18n="@@personalApiKeysName">Key name</label>
                            <input id="personal-api-key-name" class="form-control" name="keyName"
                                   [ngModel]="personalKeyName" (ngModelChange)="updatePersonalKeyName($event)"
                                   (keydown.enter)="$event.preventDefault(); submitPersonalKey()"
                                   [maxlength]="keyInfo.maxNameLength" required>
                        </div>
                        <div class="form-group" *ngIf="!editingPersonalKey" [class.has-error]="personalKeyFormStarted && personalKeyPinMissing">
                            <label for="personal-api-key-pin" class="control-label" i18n="@@personalApiKeysPin">PIN</label>
                            <input id="personal-api-key-pin" class="form-control" type="password" name="keyPin"
                                   autocomplete="new-password" [ngModel]="personalKeyPin"
                                   (ngModelChange)="updatePersonalKeyPin($event)"
                                   (keydown.enter)="$event.preventDefault(); submitPersonalKey()"
                                   [minlength]="keyInfo.minPinLength" [maxlength]="keyInfo.maxPinLength" required>
                            <small [class.text-danger]="personalKeyFormStarted && personalKeyPinMissing" i18n="@@personalApiKeysPinHelp">PIN must contain at least {{keyInfo.minPinLength}} characters; words are allowed.</small>
                        </div>
                        <div class="form-group" *ngIf="!editingPersonalKey && keyInfo.scopes.length > 1">
                            <label for="personal-api-key-scope" i18n="@@personalApiKeysScope">Use</label>
                            <select id="personal-api-key-scope" class="form-control" name="keyScope"
                                    [ngModel]="personalKeyScope" (ngModelChange)="updatePersonalKeyScope($event)">
                                <option *ngFor="let scope of keyInfo.scopes" [value]="scope.name">{{scope.title}}</option>
                            </select>
                        </div>
                        <div class="form-group" *ngIf="personalKeyFormScope as scope" [class.has-error]="personalKeyFormStarted && personalKeyTargetMissing">
                            <label for="personal-api-key-target" class="control-label">{{scope.targetLabel}}</label>
                            <input id="personal-api-key-target" class="form-control" name="keyTarget"
                                   [ngModel]="personalKeyTarget" (ngModelChange)="updatePersonalKeyTarget($event)"
                                   (keydown.enter)="$event.preventDefault(); submitPersonalKey()"
                                   [disabled]="!!editingPersonalKey?.origin" required>
                            <small *ngIf="!editingPersonalKey?.origin" [class.text-danger]="personalKeyFormStarted && personalKeyTargetMissing">{{scope.targetHelp}}</small>
                            <small *ngIf="editingPersonalKey?.origin as origin" i18n="@@personalApiKeysBorrowedEdit">This key is borrowed from {{origin}}. Change its folders there.</small>
                        </div>
                        <ng-container *ngIf="editingPersonalKey">
                            <button class="timButton" type="button" (click)="renamePersonalKey()"
                                    [disabled]="personalKeyBusy || personalKeyNameMissing || personalKeyTargetMissing"
                                    i18n="@@personalApiKeysRename">Save</button>
                            <button class="timButton" type="button" (click)="cancelPersonalKeyEdit()"
                                    [disabled]="personalKeyBusy" i18n="@@personalApiKeysCancel">Cancel</button>
                        </ng-container>
                        <button *ngIf="!editingPersonalKey" class="timButton" type="button" (click)="createPersonalKey()"
                                [disabled]="personalKeyBusy || personalKeyNameMissing || personalKeyTargetMissing || personalKeyPinMissing"
                                i18n="@@personalApiKeysCreate">Create key</button>
                        <div class="form-group personal-key-import" *ngIf="!editingPersonalKey">
                            <label for="personal-api-key-import" i18n="@@personalApiKeysImport">Add a key from another TIM</label>
                            <textarea id="personal-api-key-import" class="form-control" rows="2"
                                      [ngModel]="importedPersonalKey" (ngModelChange)="updateImportedPersonalKey($event)" name="keyImport"
                                      placeholder="name:eyJ…"></textarea>
                            <small i18n="@@personalApiKeysImportHelp">Paste the text from Copy to another TIM. The key name above is used if given; otherwise the copied name.</small>
                            <div>
                                <button class="timButton" type="button" (click)="importPersonalKey()"
                                        [disabled]="personalKeyBusy || !importedPersonalKey.trim()"
                                        i18n="@@personalApiKeysImportButton">Add key</button>
                            </div>
                        </div>
                    </div>
                </ng-container>
            </bootstrap-form-panel>
            <bootstrap-form-panel [disabled]="saving" title="Delete your account" i18n-title anchorId="prefs_delAcc"
                                  [showHeadingAnchors]="true" [collapsible]="true">
                <ul>
                    <li i18n="@@deleteAccountSignIn">You are logged out at once, and you cannot log in with this account any more. Your password and API keys stop working.</li>
                    <li i18n="@@deleteAccountContent">Your documents, answers and name are not removed from TIM. If you do not want your documents to stay, delete them before you delete the account.</li>
                    <li i18n="@@deleteAccountRestore">You cannot restore the account yourself. A new account does not get the documents, answers or rights of the old one.</li>
                    <li i18n="@@deleteAccountEmailOnly">Only an account registered by email can be deleted here, not one that comes from your organization.</li>
                </ul>
                <button class="timButton btn-danger"
                        (click)="beginDeleteAccount()"
                        *ngIf="!deletingAccount" i18n>Delete account...
                </button>
                <div *ngIf="deletingAccount">
                    <ng-container i18n>
                        To delete your account, please type your username ({{ user.name }}) in the field below
                        and then click "Delete account now".
                    </ng-container>
                    <div class="form-inline">
                        <input class="form-control"
                               type="text"
                               name="deleteConfirmName"
                               [(ngModel)]="deleteConfirmName">
                        <button [disabled]="user.name !== deleteConfirmName"
                                class="timButton btn-danger"
                                (click)="deleteAccount()" i18n>Delete account now
                        </button>
                        <button class="timButton btn-default" (click)="deletingAccount = false" i18n>Cancel</button>
                    </div>
                </div>
            </bootstrap-form-panel>
        </div>
    `,
    styleUrls: ["settings.component.scss"],
})
export class SettingsComponent implements DoCheck, AfterViewInit {
    saving = false;
    settings: SettingsWithStylePath;
    notifications: GroupedNotification[];
    storageClear = false;
    user: IFullUser;
    deletingAccount = false;
    deleteConfirmName = "";
    contacts: IUserContact[];
    userContacts = new Map<Channel, IUserContact[]>();
    userAPIKeys: IUserApiKey[] = [];
    personalKeys?: PersonalApiKeys;
    personalKeysOpen = false;
    personalKeyBusy = false;
    personalKeyName = "";
    personalKeyPin = "";
    personalKeyTarget = "";
    personalKeyScope = "";
    editingPersonalKey?: PersonalApiKey;
    private personalKeyDraftName = "";
    private personalKeyDraftTarget = "";
    createdPersonalKey?: string;
    // The address of the key's folder, the username and the key, for the
    // address question of tim_sync and of the TIM to TIM transfer.
    createdPersonalKeyTransfer?: string;
    personalKeyCopyError = false;
    exportedPersonalKey?: string;
    exportedPersonalKeyCopied = false;
    importedPersonalKey = "";
    userEmailContacts: IUserContact[] = [];
    canRemoveCustomContacts = true;
    primaryEmail!: IUserContact;
    channelNames = EDITABLE_CONTACT_CHANNELS;
    verificationSentSet = new Set<IUserContact>();
    contactOrigins = CONTACT_ORIGINS;
    currentStyles?: StyleDocumentInfo[] = undefined;
    currentQuickStyles?: StyleDocumentInfo[] = undefined;
    primaryChangeVerificationSent = false;
    showUserStyles = false;
    private readonly style: HTMLStyleElement;
    private readonly consent: ConsentType | undefined;
    private allNotificationsFetched = false;
    cbCount = 0;
    tableData: TimTable = {
        hide: {edit: false, insertMenu: true, editMenu: true},
        hideSaveButton: true,
        isPreview: false,
        table: {},
        filterRow: true,
        cbColumn: true,
        maxRows: "800px",
        maxWidth: "100%",
        maxCols: "100%",
        headers: STYLE_TABLE_HEADERS,
        hiddenColumns: HIDDEN_COLUMNS_OFFICIAL_ONLY,
    };
    @ViewChildren(TimTableComponent)
    timTable!: QueryList<TimTableComponent>;
    userStyles: number[] = [];
    loadingUserStyle = false;
    @ViewChild("stylesTabs", {static: false}) stylesTabs!: TabsetComponent;
    styleError?: {title: string; message: string};

    constructor(private http: HttpClient, private cdr: ChangeDetectorRef) {
        this.getKeys();
        this.user = settingsglobals().current_user;
        this.consent = this.user.consent;
        this.settings = settingsglobals().userPrefs;
        this.settings.style_path = this.currentStyle;
        this.notifications = this.groupNotifications(
            settingsglobals().notifications
        );
        this.contacts = settingsglobals().contacts;

        const currentCustom = document.querySelector<HTMLStyleElement>(
            "style[data-style-origin='user-prefs-custom']"
        );
        if (currentCustom) {
            this.style = currentCustom;
        } else {
            this.style = document.createElement("style");
            document.getElementsByTagName("head")[0].appendChild(this.style);
        }

        this.collectUserContacts();
        this.primaryEmail = this.getContactsFor(Channel.EMAIL).find(
            (c) => c.primary
        )!;
        this.tableData.cbCallBack = this.cbChanged;
    }

    // region Styles tab

    /**
     * Load the keys when their panel is opened for the first time.
     *
     * @param open Whether the panel is now open.
     */
    async onPersonalKeysToggle(open: boolean) {
        this.personalKeysOpen = open;
        if (
            this.personalKeysOpen &&
            !this.personalKeys &&
            !this.personalKeyBusy
        ) {
            await this.loadPersonalKeys();
            // After an error, opening the panel again tries again.
            this.personalKeysOpen = !!this.personalKeys;
            this.cdr.detectChanges();
        }
    }

    async loadPersonalKeys() {
        this.personalKeyBusy = true;
        const r = await toPromise(
            this.http.get<PersonalApiKeys>("/settings/personalApiKeys")
        );
        this.personalKeyBusy = false;
        if (r.ok) {
            this.personalKeys = r.result;
        } else {
            await showMessageDialog(r.result.error.error);
        }
        this.cdr.detectChanges();
    }

    updatePersonalKeyName(name: string) {
        this.personalKeyName = name;
        this.cdr.detectChanges();
    }

    updatePersonalKeyPin(pin: string) {
        this.personalKeyPin = pin;
        this.cdr.detectChanges();
    }

    updatePersonalKeyTarget(target: string) {
        this.personalKeyTarget = target;
        this.cdr.detectChanges();
    }

    updatePersonalKeyScope(scope: string) {
        this.personalKeyScope = scope;
        this.cdr.detectChanges();
    }

    editPersonalKey(key: PersonalApiKey) {
        if (this.personalKeyBusy || this.createdPersonalKey) {
            return;
        }
        if (!this.editingPersonalKey) {
            this.personalKeyDraftName = this.personalKeyName;
            this.personalKeyDraftTarget = this.personalKeyTarget;
        }
        this.editingPersonalKey = key;
        this.personalKeyName = key.name;
        this.personalKeyTarget = key.target;
        this.cdr.detectChanges();
    }

    cancelPersonalKeyEdit() {
        this.editingPersonalKey = undefined;
        this.personalKeyName = this.personalKeyDraftName;
        this.personalKeyDraftName = "";
        this.personalKeyTarget = this.personalKeyDraftTarget;
        this.personalKeyDraftTarget = "";
        this.cdr.detectChanges();
    }

    submitPersonalKey() {
        if (this.editingPersonalKey) {
            void this.renamePersonalKey();
        } else {
            void this.createPersonalKey();
        }
    }

    async renamePersonalKey() {
        const key = this.editingPersonalKey;
        if (
            !key ||
            this.personalKeyBusy ||
            !this.personalKeyName.trim() ||
            (!this.personalKeyTarget.trim() && !key.origin)
        ) {
            return;
        }
        this.personalKeyBusy = true;
        // The folders of a borrowed key are changed on its home TIM.
        const r = await toPromise(
            this.http.put<{name: string; target: string}>(
                `/settings/personalApiKeys/${key.id}`,
                key.origin
                    ? {name: this.personalKeyName}
                    : {
                          name: this.personalKeyName,
                          target: this.personalKeyTarget,
                      }
            )
        );
        this.personalKeyBusy = false;
        if (r.ok) {
            key.name = r.result.name;
            key.target = r.result.target;
            this.cancelPersonalKeyEdit();
        } else {
            await showMessageDialog(r.result.error.error);
        }
        this.cdr.detectChanges();
    }

    async copyPersonalKey(text?: string) {
        if (!this.createdPersonalKey || this.personalKeyBusy) {
            return;
        }
        this.personalKeyBusy = true;
        this.personalKeyCopyError = false;
        try {
            await navigator.clipboard.writeText(
                text ?? this.createdPersonalKey
            );
            this.createdPersonalKey = undefined;
            this.createdPersonalKeyTransfer = undefined;
        } catch {
            this.personalKeyCopyError = true;
        } finally {
            this.personalKeyBusy = false;
            this.cdr.detectChanges();
        }
    }

    updateImportedPersonalKey(text: string) {
        this.importedPersonalKey = text;
        this.cdr.detectChanges();
    }

    closeExportedPersonalKey() {
        this.exportedPersonalKey = undefined;
        this.cdr.detectChanges();
    }

    closeCreatedPersonalKey() {
        this.createdPersonalKey = undefined;
        this.createdPersonalKeyTransfer = undefined;
        this.personalKeyCopyError = false;
        this.cdr.detectChanges();
    }

    async exportPersonalKey(key: PersonalApiKey) {
        if (this.personalKeyBusy) {
            return;
        }
        this.personalKeyBusy = true;
        const r = await toPromise(
            this.http.get<{text: string}>(
                `/settings/personalApiKeys/${key.id}/export`
            )
        );
        this.personalKeyBusy = false;
        if (!r.ok) {
            await showMessageDialog(r.result.error.error);
            this.cdr.detectChanges();
            return;
        }
        this.exportedPersonalKey = r.result.text;
        this.exportedPersonalKeyCopied = false;
        try {
            await navigator.clipboard.writeText(r.result.text);
            this.exportedPersonalKeyCopied = true;
        } catch {
            // The text is shown for copying by hand.
        }
        this.cdr.detectChanges();
    }

    async importPersonalKey() {
        if (
            !this.personalKeys ||
            this.personalKeyBusy ||
            !this.importedPersonalKey.trim()
        ) {
            return;
        }
        // Someone could give a key text made up by themselves, so tell
        // whose key and which folders are added.
        const copied = decodeCopiedKey(this.importedPersonalKey);
        if (
            copied &&
            !window.confirm(
                $localize`:@@personalApiKeysConfirmImport:Add the key ${copied.name}:name: of the user ${copied.owner}:owner:, which works in the folders ${copied.target}:folders:, made on ${copied.origin}:origin:? Add only a key that you made yourself.`
            )
        ) {
            return;
        }
        this.personalKeyBusy = true;
        const r = await toPromise(
            this.http.post<PersonalApiKey>("/settings/personalApiKeys/import", {
                text: this.importedPersonalKey,
                name: this.personalKeyName,
            })
        );
        this.personalKeyBusy = false;
        if (r.ok) {
            this.personalKeys.keys.push(r.result);
            this.importedPersonalKey = "";
            this.personalKeyName = "";
        } else {
            await showMessageDialog(r.result.error.error);
        }
        this.cdr.detectChanges();
    }

    async createPersonalKey() {
        if (
            !this.personalKeys ||
            this.personalKeyBusy ||
            !this.personalKeyName.trim() ||
            !this.personalKeyTarget.trim() ||
            this.personalKeyPin.length < this.personalKeys.minPinLength
        ) {
            return;
        }
        this.personalKeyBusy = true;
        const r = await toPromise(
            this.http.post<PersonalApiKey & {key: string}>(
                "/settings/personalApiKeys",
                {
                    name: this.personalKeyName,
                    pin: this.personalKeyPin,
                    target: this.personalKeyTarget,
                    scope: this.selectedPersonalKeyScope?.name,
                }
            )
        );
        this.personalKeyBusy = false;
        if (r.ok) {
            const {key, ...info} = r.result;
            this.personalKeys.keys.push(info);
            this.createdPersonalKey = key;
            const folder = info.target.split(",")[0].trim();
            this.createdPersonalKeyTransfer =
                info.scope === "zip_push" && folder
                    ? `tim-transfer ${location.origin}/${folder} ${this.user.name} ${key}`
                    : undefined;
            this.personalKeyName = "";
            this.personalKeyPin = "";
            this.personalKeyTarget = "";
        } else {
            await showMessageDialog(r.result.error.error);
        }
        this.cdr.detectChanges();
    }

    // Whether something has been typed into the key form. Until then the
    // missing fields are not shown in red, only the buttons stay disabled.
    get personalKeyFormStarted(): boolean {
        return !!(
            this.personalKeyName.trim() ||
            this.personalKeyPin ||
            this.personalKeyTarget.trim()
        );
    }

    // Fields of the key form that are not yet filled in well enough; the
    // template shows them in red and keeps the buttons disabled.
    get personalKeyNameMissing(): boolean {
        return !this.personalKeyName.trim();
    }

    get personalKeyTargetMissing(): boolean {
        return (
            !this.personalKeyTarget.trim() && !this.editingPersonalKey?.origin
        );
    }

    get personalKeyPinMissing(): boolean {
        return (
            !this.editingPersonalKey &&
            this.personalKeyPin.length < (this.personalKeys?.minPinLength ?? 0)
        );
    }

    // The scope whose target the form shows: that of the edited key, or
    // the one chosen for a new key.
    get personalKeyFormScope(): PersonalApiKeyScope | undefined {
        if (this.editingPersonalKey) {
            const name = this.editingPersonalKey.scope;
            return this.personalKeys?.scopes.find((s) => s.name === name);
        }
        return this.selectedPersonalKeyScope;
    }

    /** The use of the key being made: the chosen one, or the first. */
    get selectedPersonalKeyScope(): PersonalApiKeyScope | undefined {
        const scopes = this.personalKeys?.scopes ?? [];
        return (
            scopes.find((s) => s.name === this.personalKeyScope) ?? scopes[0]
        );
    }

    /**
     * Enable or disable a key at once when its checkbox is changed.
     *
     * @param key The key.
     * @param event Change event of the checkbox.
     */
    async enablePersonalKey(key: PersonalApiKey, event: Event) {
        const box = event.target as HTMLInputElement;
        this.personalKeyBusy = true;
        const r = await toPromise(
            this.http.put<{enabled: boolean}>(
                `/settings/personalApiKeys/${key.id}/enabled`,
                {enabled: box.checked}
            )
        );
        this.personalKeyBusy = false;
        if (r.ok) {
            key.enabled = r.result.enabled;
        } else {
            // The binding does not change, so it would not reset the box.
            box.checked = key.enabled;
            await showMessageDialog(r.result.error.error);
        }
        this.cdr.detectChanges();
    }

    async deletePersonalKey(key: PersonalApiKey) {
        if (
            !window.confirm(
                $localize`:@@personalApiKeysConfirmDelete:Delete this API key?`
            )
        ) {
            return;
        }
        this.personalKeyBusy = true;
        const r = await toPromise(
            this.http.delete(`/settings/personalApiKeys/${key.id}`)
        );
        this.personalKeyBusy = false;
        if (r.ok && this.personalKeys) {
            this.personalKeys.keys = this.personalKeys.keys.filter(
                (k) => k.id !== key.id
            );
            if (this.editingPersonalKey?.id === key.id) {
                this.cancelPersonalKeyEdit();
            }
        } else if (!r.ok) {
            await showMessageDialog(r.result.error.error);
        }
        this.cdr.detectChanges();
    }

    /**
     * Fetches the user's API keys from the server.
     */
    async getKeys() {
        const r = await toPromise(
            this.http.get<IUserApiKey[]>("/translations/apiKeys")
        );
        if (r.ok) {
            this.userAPIKeys = r.result;
        }
    }

    async deleteSelectedStyle(
        style: StyleDocumentInfo,
        styleType: StyleSelectionType
    ) {
        switch (styleType) {
            case "active":
                this.settings.style_doc_ids = this.doDeleteSelectedStyle(
                    style,
                    this.currentStyles
                );
                break;
            case "quick":
                this.settings.quick_select_style_doc_ids =
                    this.doDeleteSelectedStyle(style, this.currentQuickStyles);
                break;
        }
        this.loadingUserStyle = true;
        this.cdr.detectChanges();
        await this.submit(false);
        this.loadingUserStyle = false;
        this.cdr.detectChanges();
    }

    private doDeleteSelectedStyle(
        style: StyleDocumentInfo,
        styleList?: StyleDocumentInfo[]
    ) {
        if (!styleList) {
            return [];
        }

        const styleIndex = styleList.indexOf(style);
        styleList.splice(styleIndex, 1);
        return styleList.map((s) => s.docId);
    }

    async onStyleDrop(event: DndDropEvent, styleType: StyleSelectionType) {
        switch (styleType) {
            case "active":
                this.settings.style_doc_ids = this.doChangeStyleOrder(
                    event.data as number,
                    event.index ?? 0,
                    this.currentStyles
                );
                break;
            case "quick":
                this.settings.quick_select_style_doc_ids =
                    this.doChangeStyleOrder(
                        event.data as number,
                        event.index ?? 0,
                        this.currentQuickStyles
                    );
                break;
        }
        this.loadingUserStyle = true;
        this.cdr.detectChanges();
        await this.submit();
        this.loadingUserStyle = false;
        this.cdr.detectChanges();
    }

    private doChangeStyleOrder(
        styleDocId: number,
        newIndex: number,
        styleList?: StyleDocumentInfo[]
    ) {
        if (!styleList) {
            return [];
        }

        const oldIndex = styleList.findIndex((d) => d.docId == styleDocId);
        // Don't move if we're inserting directly above or below current item (i.e. not actually moving)
        if (newIndex == oldIndex || newIndex == oldIndex + 1) {
            return styleList.map((s) => s.docId);
        }
        // If we're moving down the list, first splice will move all items after oldIndex down by one index
        if (newIndex > oldIndex) {
            newIndex--;
        }
        const item = styleList[oldIndex];
        styleList.splice(oldIndex, 1);
        styleList.splice(newIndex, 0, item);
        return styleList.map((s) => s.docId);
    }

    changeStyleTab(index: number) {
        const tab = this.stylesTabs.tabs[index];
        if (tab) {
            tab.active = true;
            this.cdr.detectChanges();
        }
    }

    get styleTable() {
        if (this.timTable.length == 0) {
            return undefined;
        }
        return this.timTable.first;
    }

    addSelectedStylesTo(styleType: StyleSelectionType) {
        switch (styleType) {
            case "active":
                this.settings.style_doc_ids = this.getMergedSelectedStyles(
                    this.settings.style_doc_ids
                );
                break;
            case "quick":
                this.settings.quick_select_style_doc_ids =
                    this.getMergedSelectedStyles(
                        this.settings.quick_select_style_doc_ids
                    );
                break;
        }
        void this.submit();
    }

    private getMergedSelectedStyles(currentStyles: number[]) {
        const table = this.timTable.first;
        const currentStylesSet = new Set(currentStyles);
        const newStyles = table
            .getCheckedRows(0, true)
            .map((s) => +s[0])
            .filter((d) => !currentStylesSet.has(d));
        return [...currentStyles, ...newStyles];
    }

    resetSelectedStyles() {
        if (this.settings.style_path) {
            this.currentStyle = this.settings.style_path;
        }
        const tab = this.styleTable;
        if (tab) {
            tab.clearChecked();
        }
    }

    get userContactEntries() {
        return [...this.userContacts.entries()];
    }

    cbChanged = (cbs: boolean[], n: number, index: number) => {
        this.cbCount = n;
        if (n == 0) {
            this.resetSelectedStyles();
            this.cdr.detectChanges();
            return;
        }
        this.saving = true;
        this.loadingUserStyle = true;
        this.cdr.detectChanges();
        (async () => {
            await this.previewSelectedStyles();
            this.saving = false;
            this.loadingUserStyle = false;
            this.cdr.detectChanges();
        })();
    };

    async previewSelectedStyles() {
        this.styleError = undefined;
        const table = this.timTable.first;
        const selStyles = table.getCheckedRows(0, true).map((s) => s[0]);

        const r = await toPromise<string, {error: string}>(
            this.http.get("/styles/path", {
                params: {
                    docs: selStyles.join(","),
                },
                responseType: "text",
            })
        );

        if (r.ok) {
            this.currentStyle = r.result;
        } else {
            this.styleError = {
                title: $localize`Could not preview the style`,
                message: $localize`There was an error loading the style. Please report this to the style's maintainer.`,
            };
        }
    }

    set currentStyle(path: string) {
        replaceStyle("user-prefs-style", path);
    }

    get currentStyle() {
        return document
            .querySelector(
                'link[rel="stylesheet"][data-style-origin="user-prefs-style"]'
            )!
            .getAttribute("href")!
            .substring(1);
    }

    canRemoveContact(contact: IUserContact): boolean {
        if (contact.primary) {
            return false;
        }
        if (contact.origin == ContactOrigin.Custom) {
            return this.canRemoveCustomContacts || !contact.verified;
        }
        return false;
    }

    private updateShowSelected() {
        this.tableData.hiddenRows = this.showUserStyles ? [] : this.userStyles;
        this.tableData.hiddenColumns = this.showUserStyles
            ? HIDDEN_COLUMNS_OFFICIAL_USERS
            : HIDDEN_COLUMNS_OFFICIAL_ONLY;
    }

    async changeUserStyleVisibility(newVal: boolean) {
        this.resetSelectedStyles();
        this.showUserStyles = newVal;
        this.updateShowSelected();
        const tab = this.styleTable;
        if (tab) {
            await tab.updateFilter();
            tab.c();
        }
    }

    async reloadStyleTable() {
        this.showUserStyles = false;
        this.updateShowSelected();
        // Ensure table is loaded
        await timeout();
        const tab = this.styleTable;
        if (tab) {
            tab.reInitialize();
            tab.filterRow = 1;
            tab.c();
        }
    }

    private async updateSelectedStyles() {
        this.styleError = undefined;
        if (this.settings.style_doc_ids.length == 0) {
            this.currentStyles = [];
            this.cdr.detectChanges();
        }
        if (this.settings.quick_select_style_doc_ids.length == 0) {
            this.currentQuickStyles = [];
            this.cdr.detectChanges();
        }
        if (
            this.settings.quick_select_style_doc_ids.length == 0 &&
            this.settings.style_doc_ids.length == 0
        ) {
            return;
        }
        const allStyleDocIds = new Set([
            ...this.settings.style_doc_ids,
            ...this.settings.quick_select_style_doc_ids,
        ]);
        const r = await toPromise(
            this.http.get<StyleDocumentInfo[]>("/styles", {
                params: {
                    all: true,
                    docs: [...allStyleDocIds].join(","),
                },
            })
        );

        if (r.ok) {
            const allStyleDocs = r.result;
            const userStyles = new Set(this.settings.style_doc_ids);
            const orderMap: Record<number, number> = this.settings.style_doc_ids
                .map((s, i) => ({[s]: i}))
                .reduce((prev, cur) => ({...prev, ...cur}), {});

            const userQuickStyles = new Set(
                this.settings.quick_select_style_doc_ids
            );
            const quickOrderMap: Record<number, number> =
                this.settings.quick_select_style_doc_ids
                    .map((s, i) => ({[s]: i}))
                    .reduce((prev, cur) => ({...prev, ...cur}), {});

            const allUserStyles = new Set([...userStyles, ...userQuickStyles]);

            for (const styleDoc of allStyleDocs) {
                allUserStyles.delete(styleDoc.docId);
            }

            for (const missingStyleDoc of allUserStyles) {
                allStyleDocs.push({
                    docId: missingStyleDoc,
                    description: $localize`This style document was deleted`,
                    path: `${missingStyleDoc}`,
                    name: $localize`Deleted style (id: ${missingStyleDoc})`,
                    type: $localize`Deleted style`,
                });
            }

            for (const styleDoc of allStyleDocs) {
                if (styleDoc.type === undefined) {
                    styleDoc.type = "private";
                }
                if (styleDoc.name === undefined) {
                    styleDoc.name = $localize`Private style`;
                }
                if (styleDoc.description === undefined) {
                    styleDoc.description = $localize`This style is private or has no description`;
                }
            }

            const allStyleDocsUser = allStyleDocs.filter((d) =>
                userStyles.has(d.docId)
            );
            const allStyleDocsQuick = allStyleDocs.filter((d) =>
                userQuickStyles.has(d.docId)
            );

            // Reorder styles back in the correct order because ordering matters
            const allStyleDocsUserOrdered = [];
            for (const style of allStyleDocsUser) {
                allStyleDocsUserOrdered[orderMap[style.docId]] = style;
            }

            const allStyleDocsQuickOrdered = [];
            for (const style of allStyleDocsQuick) {
                allStyleDocsQuickOrdered[quickOrderMap[style.docId]] = style;
            }

            this.currentStyles = allStyleDocsUserOrdered;
            this.currentQuickStyles = allStyleDocsQuickOrdered;
            this.cdr.detectChanges();
        } else {
            this.styleError = {
                title: $localize`Could not load selected styles`,
                message: r.result.error.error,
            };
            this.cdr.detectChanges();
        }
    }

    async updateAvailableStyles() {
        this.styleError = undefined;
        this.tableData.table = {};
        const r = await toPromise(
            this.http.get<StyleDocumentInfoAll[]>("/styles")
        );
        if (r.ok) {
            this.tableData.table = {
                columns: [{}, {whiteSpace: "nowrap", width: "100%"}, {}, {}],
                rows: [
                    ...r.result.map((s) => ({
                        row: [
                            `${s.docId}`,
                            `<a href="/view/${s.path}">${s.name}</a>`,
                            s.description,
                            s.type,
                        ],
                    })),
                ],
            };

            this.userStyles = r.result
                .map((s, i) => ({
                    i,
                    userStyle: s.path.startsWith("styles/user"),
                }))
                .filter((s) => s.userStyle)
                .map((s) => s.i);

            this.tableData.hiddenRows = this.userStyles;
        } else {
            this.styleError = {
                title: $localize`Could not load available styles`,
                message: r.result.error.error,
            };
        }
    }

    async ngOnInit() {
        polyfill({
            // Use this to make use of the scroll behaviour.
            dragImageTranslateOverride:
                scrollBehaviourDragImageTranslateOverride,
            forceApply: isIOS(),
        });

        window.addEventListener("touchmove", () => {}, {passive: false});

        await this.prefillPersonalKey();
        await this.updateSelectedStyles();
    }

    /** Fill in a new personal key from the address, as the ZIP transfer
     * section of a folder's manage page links here: ?apiKeyTarget=folder. */
    private async prefillPersonalKey() {
        const params = new URLSearchParams(location.search);
        const target = params.get("apiKeyTarget");
        if (!target) {
            return;
        }
        await this.loadPersonalKeys();
        if (!this.personalKeys) {
            return;
        }
        this.personalKeysOpen = true;
        const scope = params.get("apiKeyScope");
        if (scope && this.personalKeys.scopes.some((s) => s.name === scope)) {
            this.personalKeyScope = scope;
        }
        this.personalKeyTarget = target;
        // The last part of the (first) folder is enough as a name: the key
        // list shows the folders too, and the name can be changed.
        const folder = target.split(",")[0].trim().replace(/\/+$/, "");
        const name = folder.slice(folder.lastIndexOf("/") + 1) || folder;
        this.personalKeyName = name.slice(0, this.personalKeys.maxNameLength);
        this.cdr.detectChanges();
        document
            .getElementById("prefs_personalApiKeys")
            ?.scrollIntoView({block: "start"});
        document.getElementById("personal-api-key-pin")?.focus();
    }

    async ngAfterViewInit() {
        await this.updateAvailableStyles();
    }

    ngDoCheck() {
        this.style.innerHTML = this.settings.custom_css;
    }

    async addPrintSettings() {
        const resp = await toPromise(
            this.http.get("/static/stylesheets/userPrintSettings.css", {
                responseType: "text",
            })
        );
        if (!resp.ok) {
            return;
        }
        this.settings.custom_css += resp.result;
    }

    // endregion

    // region Account and contacts

    /**
     * Open a dialog for user to add additional contact information.
     */
    openContactInfoDialog() {
        void to2(
            showAddContactDialog((contact) => {
                this.updateContacts(contact.channel, (contacts) => [
                    ...contacts,
                    contact,
                ]);
                this.cdr.detectChanges();
            })
        );
    }

    /**
     * Opens a dialog for user to add API keys for translators.
     */
    openAPIKeyDialog() {
        void to2(
            showAddAPIKeyDialog((key) => {
                this.userAPIKeys.push(key);
                this.cdr.detectChanges();
            })
        );
    }

    private getContactsFor(channel: Channel): IUserContact[] {
        if (!EDITABLE_CONTACT_CHANNELS[channel]) {
            return [];
        }
        let result = this.userContacts.get(channel);
        if (!result) {
            result = [];
            this.userContacts.set(channel, result);
        }
        return result;
    }

    private updateContacts(
        channel: Channel,
        update: (contacts: IUserContact[]) => IUserContact[]
    ) {
        const newContacts = update(this.getContactsFor(channel)).sort((a, b) =>
            a.contact.localeCompare(b.contact)
        );
        if (channel == Channel.EMAIL) {
            this.userEmailContacts = newContacts;
            this.canRemoveCustomContacts =
                newContacts.filter(
                    (c) => c.origin == ContactOrigin.Custom && c.verified
                ).length > 1;
        }
        this.userContacts.set(channel, newContacts);
    }

    private collectUserContacts() {
        this.userContacts.clear();
        this.userEmailContacts = this.getContactsFor(Channel.EMAIL);
        for (const contactInfo of this.contacts) {
            if (!EDITABLE_CONTACT_CHANNELS[contactInfo.channel]) {
                continue;
            }
            this.getContactsFor(contactInfo.channel).push(contactInfo);
        }
        for (const ch of this.userContacts.keys()) {
            this.updateContacts(ch, (c) => c);
        }
    }

    async resendVerification(contact: IUserContact) {
        this.saving = true;
        await toPromise(
            this.http.post("/contacts/add", {
                contact_info_type: contact.channel,
                contact_info: contact.contact,
                resend_if_exists: true,
            })
        );
        this.saving = false;
        this.verificationSentSet.add(contact);
        // TODO: Figure out why this is needed for change detection
        this.cdr.detectChanges();
    }

    async deleteContact(contact: IUserContact) {
        this.saving = true;
        const r = await toPromise(
            this.http.post("/contacts/remove", {
                contact_info_type: contact.channel,
                contact_info: contact.contact,
            })
        );
        this.saving = false;
        if (r.ok) {
            this.updateContacts(contact.channel, (contacts) =>
                contacts.filter((c) => c != contact)
            );
        } else {
            await showMessageDialog(r.result.error.error);
        }
        // TODO: Figure out why this is needed for change detection
        this.cdr.detectChanges();
    }

    /**
     * Removes the user's key.
     * @param key the key to be removed
     */
    async deleteKey(key: IUserApiKey) {
        this.saving = true;
        const r = await toPromise(
            this.http.delete("/translations/apiKeys", {
                body: {
                    translator: key.translator,
                    apikey: key.APIkey,
                },
            })
        );
        this.saving = false;
        if (r.ok) {
            this.userAPIKeys.splice(this.userAPIKeys.indexOf(key), 1);
        } else {
            await showMessageDialog(r.result.error.error);
        }
        // TODO: Figure out why this is needed for change detection
        this.cdr.detectChanges();
    }

    /**
     * Checks the quota left for the chosen key and updates it to the progress bar.
     * @param key the key the quota of which is checked
     */
    async checkQuota(key: IUserApiKey) {
        const r = await toPromise(
            this.http.post<ITranslatorUsage>("/translations/apiKeys/quota", {
                translator: key.translator,
                apikey: key.APIkey,
            })
        );
        if (r.ok) {
            key.quotaChecked = true;
            key.availableQuota = r.result.character_limit;
            key.usedQuota = r.result.character_count;

            // TODO: Figure out why this is needed for change detection
            this.cdr.detectChanges();
        } else {
            await showMessageDialog(r.result.error.error);
        }
    }

    saveUserAccountInfo = async () => {
        this.primaryChangeVerificationSent = false;
        if (this.user.email == this.primaryEmail.contact) {
            return;
        }

        this.saving = true;
        const r = await toPromise(
            this.http.post<{verify: boolean}>("/contacts/primary", {
                contact: this.primaryEmail.contact,
                channel: this.primaryEmail.channel,
            })
        );
        this.saving = false;

        const currentPrimary = this.getContactsFor(Channel.EMAIL).find(
            (p) => p.primary
        )!;
        if (r.ok && r.result.verify) {
            this.user.email = this.primaryEmail.contact;
            currentPrimary.primary = false;
            this.primaryEmail.primary = true;
            this.primaryChangeVerificationSent = true;
        } else if (!r.ok) {
            this.primaryEmail = currentPrimary;
            await showMessageDialog(
                $localize`Failed to change the primary email: ${r.result.error.error}`
            );
        }
    };

    // endregion

    // region Notifications

    private groupNotifications(notifications: INotification[]) {
        // Group notifications by the item
        const grouped = new Map<number, GroupedNotification>();
        for (const notification of notifications) {
            const key = notification.item.id;
            if (!grouped.has(key)) {
                grouped.set(key, {
                    item: notification.item,
                    notificationTypes: new Set(),
                });
            }
            grouped.get(key)!.notificationTypes.add(notification.type);
        }
        return Array.from(grouped.values());
    }

    isDocModify(n: GroupedNotification) {
        return (
            n.notificationTypes.has(NotificationType.DocModified) ||
            n.notificationTypes.has(NotificationType.ParAdded) ||
            n.notificationTypes.has(NotificationType.ParDeleted) ||
            n.notificationTypes.has(NotificationType.ParModified)
        );
    }

    isCommentAdd(n: GroupedNotification) {
        return n.notificationTypes.has(NotificationType.CommentAdded);
    }

    isCommentModify(n: GroupedNotification) {
        return (
            n.notificationTypes.has(NotificationType.CommentModified) ||
            n.notificationTypes.has(NotificationType.CommentDeleted)
        );
    }

    isAnswerAdd(n: GroupedNotification) {
        return n.notificationTypes.has(NotificationType.AnswerAdded);
    }

    isAnnotationAdd(n: GroupedNotification) {
        return n.notificationTypes.has(NotificationType.AnnotationAdded);
    }

    isAnnotationModify(n: GroupedNotification) {
        return (
            n.notificationTypes.has(NotificationType.AnnotationModified) ||
            n.notificationTypes.has(NotificationType.AnnotationDeleted)
        );
    }

    async getAllNotifications() {
        const resp = await toPromise(
            this.http.get<INotification[]>("/notify/all")
        );
        if (resp.ok) {
            this.notifications = this.groupNotifications(resp.result);
            this.allNotificationsFetched = true;
        } else {
            await showMessageDialog(resp.result.error.error);
        }
    }

    showGetAllNotifications() {
        return (
            this.notifications.length === settingsglobals().notificationLimit &&
            !this.allNotificationsFetched
        );
    }

    // endregion

    // region Account delete

    beginDeleteAccount() {
        this.deleteConfirmName = "";
        this.deletingAccount = true;
    }

    async deleteAccount() {
        if (
            window.confirm(
                $localize`Are you sure you want to delete your account (${this.user.name})?`
            )
        ) {
            const r = await toPromise(
                this.http.post("/settings/account/delete", {})
            );
            if (r.ok) {
                location.href = "/";
            } else {
                await showMessageDialog(r.result.error.error);
            }
        }
    }

    // endregion

    submit = async (updateSelectedStylesList: boolean = true) => {
        this.saving = true;
        const cleanSettings = {...this.settings};
        delete cleanSettings.style_path;
        const r = await toPromise(
            this.http.post<SettingsWithStylePath>(
                "/settings/save",
                cleanSettings
            )
        );
        this.saving = false;
        if (r.ok) {
            this.settings = r.result;
            this.resetSelectedStyles();

            if (updateSelectedStylesList) {
                await this.updateSelectedStyles();
            }

            notifyUserPrefsChanged(this.settings);
        } else {
            await showMessageDialog(r.result.error.error);
        }
    };

    async updateConsent() {
        if (this.consent == null) {
            return;
        }
        this.saving = true;
        await this.setConsent(this.consent);
        this.saving = false;
    }

    async clearLocalStorage() {
        window.localStorage.clear();
        this.storageClear = true;
        await timeout(3000);
        this.storageClear = false;
    }

    private async setConsent(c: ConsentType) {
        const r = await toPromise(
            this.http.post<IOkResponse>("/settings/updateConsent", {consent: c})
        );
        if (r.ok) {
            // Nothing to do.
        } else {
            await showMessageDialog(r.result.error.error);
        }
    }

    protected readonly ParMenuHandlePosition = ParMenuHandlePosition;
}

@NgModule({
    declarations: [SettingsComponent, SettingsButtonPanelComponent],
    exports: [SettingsComponent],
    imports: [
        CommonModule,
        TimTableModule,
        BrowserModule,
        TimUtilityModule,
        HttpClientModule,
        FormsModule,
        DndModule,
        TooltipModule.forRoot(),
        TabsModule.forRoot(),
        ProgressbarModule.forRoot(),
    ],
})
export class SettingsModule implements DoBootstrap {
    ngDoBootstrap(appRef: ApplicationRef): void {}
}

export const angularJsModule = createDowngradedModule((extraProviders) => {
    const platformRef = platformBrowserDynamic(extraProviders);
    return platformRef.bootstrapModule(SettingsModule);
});
doDowngrade(angularJsModule, "timSettings", SettingsComponent);
export const moduleDefs = [angularJsModule];
