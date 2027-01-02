/**
 * Dialog for showing suggestions for spelling errors.
 */

import {AngularDialogComponent} from "tim/ui/angulardialog/angular-dialog-component.directive";
import {Component, ElementRef, NgModule, ViewChild} from "@angular/core";
import type {ISpellWordInfo, PareditorController} from "tim/editor/pareditor";
import {copyToClipboard} from "tim/util/utils";
import type {SourceType} from "tim/document/editing/spellword";
import {
    ignoreSpellWord,
    isOwnWordKey,
    replaceSpellWord,
    selectSpellWord,
    spellSourceType,
    suggestionOfKey,
} from "tim/document/editing/spellword";
import {$rootScope} from "tim/util/ngimport";
import {DialogModule} from "tim/ui/angulardialog/dialog.module";
import {getCurrentEditor} from "tim/editor/editorScope";
import {TimUtilityModule} from "tim/ui/tim-utility.module";
import {CommonModule} from "@angular/common";

export interface ISpellErrorParams {
    info: ISpellWordInfo;
    dialogX: number;
    dialogY: number;
}

@Component({
    selector: "tim-spell-error-dialog",
    template: `
        <tim-dialog-frame class="overflow-visible">
            <ng-container header>
                Sanan {{options.word}} oikeinkirjoitus
            </ng-container>
            <ng-container body>
                <label class="spell-own-word"
                       title="Kirjoita oikea muoto ja paina Enter (näppäin 0 vie tähän)">
                    0
                    <input #ownWord type="text" [value]="options.word"
                           (keydown.enter)="replaceWord(ownWord.value); $event.preventDefault()">
                </label>
                <div *ngIf="suggestions.length > 0">
                    Ehdotukset (valitse myös numeronäppäimellä):
                    <ol>
                        <li *ngFor="let sug of suggestions"
                            title="Korvaa '{{options.word}}' sanalla '{{sug}}'">
                            <a (click)="replaceWord(sug); $event.stopPropagation()">{{sug}}</a>
                        </li>
                    </ol>
                </div>
                <div *ngIf="suggestions.length == 0">Ei ehdotuksia.</div>
                <tim-alert *ngIf="wordFindError">
                    Sanaa '{{options.word}}' ei löydy markdown-tekstistä.
                </tim-alert>
                <tim-alert *ngIf="copied" severity="info">
                    Sana '{{copied}}' kopioitu leikepöydälle.
                </tim-alert>
            </ng-container>
            <ng-container footer>
                <button class="timButton"
                        (click)="ignoreWord(); $event.stopPropagation()"
                        [disabled]="wordFindError"
                        title="Älä huomioi sanaa jatkossa">
                    Ohita sana
                </button>
                <button class="timButton" (click)="dismiss()">Peruuta</button>
            </ng-container>
        </tim-dialog-frame>
    `,
})
export class SpellErrorDialogComponent extends AngularDialogComponent<
    ISpellErrorParams,
    void
> {
    protected dialogName = "spellError";
    suggestions: string[] = [];
    private pare!: PareditorController;
    private type!: SourceType;
    wordFindError = false;
    // The field where the word can be written right.
    @ViewChild("ownWord") private ownWord?: ElementRef<HTMLInputElement>;
    copied?: string;

    ngOnInit() {
        const editor = getCurrentEditor();
        if (!editor) {
            throw Error("No editor was open");
        }
        this.pare = editor;
        this.type = spellSourceType();
        this.suggestions = this.data.info.suggestions;
        this.selectWord();
        // The editor has the focus, so the digit keys are taken before it.
        window.addEventListener("keydown", this.onKey, true);
        $rootScope.$applyAsync();
    }

    ngOnDestroy() {
        super.ngOnDestroy();
        window.removeEventListener("keydown", this.onKey, true);
    }

    /**
     * Replaces the word with the suggestion of a digit key.
     */
    private onKey = (ev: KeyboardEvent) => {
        const own = this.ownWord?.nativeElement;
        if (own && ev.target === own) {
            return; // The keys write the word.
        }
        if (own && isOwnWordKey(ev)) {
            ev.preventDefault();
            ev.stopPropagation();
            own.focus();
            own.select();
            return;
        }
        const sug = suggestionOfKey(ev, this.suggestions);
        if (sug !== undefined) {
            ev.preventDefault();
            ev.stopPropagation();
            this.replaceWord(sug);
        }
    };

    async ngAfterViewInit() {
        super.ngAfterViewInit();
        this.frame.setPos({
            x: this.data.dialogX - this.xOrigin!,
            y: this.data.dialogY,
        });
        await this.setHeightAutomatic();
    }

    get options() {
        return this.data.info;
    }

    ignoreWord() {
        ignoreSpellWord(this.pare, this.options, this.type);
        this.close();
    }

    selectWord() {
        if (!selectSpellWord(this.pare, this.options, this.type)) {
            this.wordFindError = true;
        }
    }

    replaceWord(s: string) {
        if (this.wordFindError) {
            copyToClipboard(s);
            this.copied = s;
            return;
        }
        replaceSpellWord(this.pare, this.options, this.type, s);
        this.close();
    }
}

@NgModule({
    declarations: [SpellErrorDialogComponent],
    imports: [CommonModule, DialogModule, TimUtilityModule],
})
export class SpellErrorDialogModule {}
