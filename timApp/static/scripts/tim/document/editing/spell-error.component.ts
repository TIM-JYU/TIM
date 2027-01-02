import type {
    ApplicationRef,
    DoBootstrap,
    OnDestroy,
    OnInit,
} from "@angular/core";
import {Component, ElementRef, Input, NgModule} from "@angular/core";
import {to2} from "tim/util/utils";
import {platformBrowserDynamic} from "@angular/platform-browser-dynamic";
import {createDowngradedModule, doDowngrade} from "tim/downgrade";
import $ from "jquery";
import {angularDialog} from "tim/ui/angulardialog/dialog.service";
import {TimUtilityModule} from "tim/ui/tim-utility.module";
import {getCurrentEditor} from "tim/editor/editorScope";
import type {ISpellWordInfo} from "tim/editor/pareditor";
import {
    ignoreSpellWord,
    isOwnWordKey,
    replaceSpellWord,
    spellSourceType,
    suggestionOfKey,
} from "tim/document/editing/spellword";
import type {
    ISpellErrorParams,
    SpellErrorDialogComponent as SpellErrorDialogComponentType,
} from "tim/document/editing/spell-error-dialog.component";
import {BrowserModule} from "@angular/platform-browser";

@Component({
    selector: "tim-spell-error",
    template: `
        <span class="dropdown-error" (click)="selectWord($event)"><ng-content></ng-content></span>
    `,
    styleUrls: ["./spell-error.component.scss"],
})
export class SpellErrorComponent implements OnInit, OnDestroy {
    @Input() private sugg!: string[];
    @Input() private count?: number;
    private dlg?: SpellErrorDialogComponentType;

    constructor(private e: ElementRef<HTMLElement>) {}

    ngOnDestroy() {
        if (this.dlg) {
            this.dlg.close();
        }
    }

    ngOnInit() {}

    async selectWord(e: MouseEvent) {
        if (this.dlg) {
            return;
        }
        const par = $(this.e.nativeElement).parents(".par");
        const info: ISpellWordInfo = {
            word: this.e.nativeElement.textContent!,
            occurrence: this.count ?? 1,
            blockIndex: par.length > 0 ? par.index() : 0, // In case we're editing a comment, there is no par class.
            suggestions: this.sugg,
        };
        if (this.e.nativeElement.ownerDocument !== document) {
            // In the separate window of the preview: a dialog would open in
            // this page, far from the word.
            showWindowMenu(this.e.nativeElement, info);
            return;
        }
        this.dlg = await showSpellErrorDialog({
            info,
            dialogX: e.clientX,
            dialogY: e.clientY,
        });
        await to2(this.dlg.result);
        this.dlg = undefined;
    }
}

const WINDOW_MENU_CLASS = "tim-spell-menu";

/**
 * Shows the suggestions for a misspelled word in a menu beside the word in
 * the document of the word, as in the separate window of the preview. A
 * suggestion is chosen by a click or by its number key; Esc or a click
 * elsewhere closes the menu.
 *
 * @param word The element of the word.
 * @param info The word and its suggestions.
 */
function showWindowMenu(word: HTMLElement, info: ISpellWordInfo) {
    const pare = getCurrentEditor();
    const doc = word.ownerDocument;
    const view = doc.defaultView;
    if (!pare || !view) {
        return;
    }
    doc.querySelector(`.${WINDOW_MENU_CLASS}`)?.remove();
    const type = spellSourceType();
    const menu = doc.createElement("div");
    menu.className = WINDOW_MENU_CLASS;
    menu.setAttribute("role", "menu");
    const r = word.getBoundingClientRect();
    Object.assign(menu.style, {
        position: "absolute",
        left: `${r.left + view.scrollX}px`,
        top: `${r.bottom + view.scrollY + 2}px`,
        zIndex: "1000",
        background: "Canvas",
        color: "CanvasText",
        border: "1px solid GrayText",
        borderRadius: "4px",
        padding: "0.3em 0.6em",
        boxShadow: "0 2px 6px rgba(0, 0, 0, 0.3)",
    });

    const close = () => {
        menu.remove();
        doc.removeEventListener("keydown", onKey, true);
        doc.removeEventListener("mousedown", onPress, true);
    };
    const notFound = () => {
        const p = doc.createElement("p");
        p.textContent = $localize`:@@spellMenuNotFound:The word was not found in the text.`;
        menu.append(p);
    };
    const choose = (s: string) => {
        if (replaceSpellWord(pare, info, type, s)) {
            close();
        } else {
            notFound();
        }
    };
    const own = doc.createElement("input");
    const onKey = (ev: KeyboardEvent) => {
        if (ev.target === own) {
            if (ev.key === "Enter") {
                choose(own.value);
            } else if (ev.key === "Escape") {
                close();
            } else {
                return; // The keys write the word.
            }
            ev.preventDefault();
            ev.stopPropagation();
            return;
        }
        const sug = suggestionOfKey(ev, info.suggestions);
        if (isOwnWordKey(ev)) {
            own.focus();
            own.select();
        } else if (sug !== undefined) {
            choose(sug);
        } else if (ev.key === "Escape") {
            close();
        } else {
            return;
        }
        // Not to the window, where Esc would close it.
        ev.preventDefault();
        ev.stopPropagation();
    };
    const onPress = (ev: MouseEvent) => {
        if (!menu.contains(ev.target as Node)) {
            close();
        }
    };

    const ownRow = doc.createElement("label");
    ownRow.title = $localize`:@@spellMenuOwnWord:Write the right form and press Enter (key 0 moves here)`;
    own.type = "text";
    own.value = info.word;
    own.style.marginLeft = "0.4em";
    ownRow.append("0", own);
    menu.append(ownRow);

    if (info.suggestions.length > 0) {
        const hint = doc.createElement("div");
        hint.textContent = $localize`:@@spellMenuKeys:Choose also with the number keys.`;
        hint.style.opacity = "0.7";
        const list = doc.createElement("ol");
        list.style.margin = "0.3em 0";
        list.style.paddingLeft = "1.6em";
        info.suggestions.forEach((s) => {
            const item = doc.createElement("li");
            const link = doc.createElement("a");
            link.href = "#";
            link.textContent = s;
            link.addEventListener("click", (ev) => {
                ev.preventDefault();
                choose(s);
            });
            item.append(link);
            list.append(item);
        });
        menu.append(hint, list);
    } else {
        const none = doc.createElement("div");
        none.textContent = $localize`:@@spellMenuNoSuggestions:No suggestions.`;
        menu.append(none);
    }
    const ignore = doc.createElement("button");
    ignore.type = "button";
    ignore.className = "timButton btn-sm";
    ignore.textContent = $localize`:@@spellMenuIgnore:Ignore word`;
    ignore.title = $localize`:@@spellMenuIgnoreTitle:Do not mark the word from now on`;
    ignore.addEventListener("click", () => {
        if (ignoreSpellWord(pare, info, type)) {
            close();
        } else {
            notFound();
        }
    });
    const cancel = doc.createElement("button");
    cancel.type = "button";
    cancel.className = "timButton btn-sm";
    cancel.textContent = $localize`:@@spellMenuCancel:Cancel`;
    cancel.style.marginLeft = "0.5em";
    cancel.addEventListener("click", close);
    menu.append(ignore, cancel);

    doc.body.append(menu);
    doc.addEventListener("keydown", onKey, true);
    doc.addEventListener("mousedown", onPress, true);
}

@NgModule({
    declarations: [SpellErrorComponent],
    imports: [BrowserModule, TimUtilityModule],
})
export class SpellModule implements DoBootstrap {
    ngDoBootstrap(appRef: ApplicationRef) {}
}

async function showSpellErrorDialog(s: ISpellErrorParams) {
    const {SpellErrorDialogComponent} = await import(
        "./spell-error-dialog.component"
    );
    return angularDialog.open<
        ISpellErrorParams,
        void,
        SpellErrorDialogComponentType
    >(SpellErrorDialogComponent, s);
}

export const spellModule = createDowngradedModule((extraProviders) => {
    const platformRef = platformBrowserDynamic(extraProviders);
    return platformRef.bootstrapModule(SpellModule);
});

doDowngrade(spellModule, "timSpellError", SpellErrorComponent);
