/**
 * Shows in the block editor why a save was returned to it, and what a merge
 * with changes saved meanwhile changed in the text that the user saved. For
 * the conflict notes of the editor text, it lets the user pick the versions
 * word by word and puts the result in the editor.
 */
import type {ApplicationRef, DoBootstrap, OnChanges} from "@angular/core";
import {
    Component,
    EventEmitter,
    HostBinding,
    HostListener,
    Input,
    NgModule,
    Output,
} from "@angular/core";
import {BrowserModule} from "@angular/platform-browser";
import {platformBrowserDynamic} from "@angular/platform-browser-dynamic";
import {createDowngradedModule, doDowngrade} from "tim/downgrade";
import type {INoteContext} from "tim/editor/conflictnotes";
import {noteContexts} from "tim/editor/conflictnotes";
import type {IDiffLine} from "tim/editor/linediff";
import {diffLines} from "tim/editor/linediff";
import type {
    IChoiceLine,
    IChoiceSegment,
    IConflictChoice,
    Side,
} from "tim/editor/conflictchoice";
import {
    applyChoices,
    conflictChoices,
    lineResult,
    pickedSide,
    pickLine,
    pickSegment,
} from "tim/editor/conflictchoice";

// A touch this long adds the part after the parts picked.
const LONG_PRESS_MS = 500;

/** Lines of the editor text, by index, to show to the user. */
export interface ILineRange {
    start: number;
    end: number;
}

export interface IConflictApply {
    // The editor text that the choices were made of.
    source: string;
    // The text with the picked notes replaced.
    text: string;
}

@Component({
    selector: "tim-merge-review",
    template: `
        <p class="merge-review-message">{{ message }}</p>
        <ng-container *ngIf="choices.length > 0">
            <p class="merge-review-help">{{ helpText }}</p>
            <p class="merge-review-legend">
                <span class="del">{{ currentLabel }}</span>
                <span class="ins">{{ otherLabel }}</span>
                <span class="result">{{ resultLabel }}</span>
            </p>
            <p class="conflict-buttons">
                <button class="btn btn-default btn-xs" (click)="pickAll('current')">{{ allCurrentLabel }}</button>
                <button class="btn btn-default btn-xs" (click)="pickAll('other')">{{ allOtherLabel }}</button>
                <button class="timButton btn-xs" (click)="apply()">{{ applyLabel }}</button>
                <button *ngIf="choices.length > defaultOpen" class="btn btn-default btn-xs" (click)="toggleAll()">{{ anyClosed() ? openAllLabel : closeAllLabel }}</button>
            </p>
            <div *ngFor="let choice of choices; let n = index" class="conflict">
                <button type="button" class="conflict-title" [attr.aria-expanded]="isOpen(choice, n)" (click)="toggle(choice, n)"><span class="conflict-toggle">{{ isOpen(choice, n) ? "▾" : "▸" }}</span> {{ conflictTitle(n) }}<ng-container *ngIf="lineNumbers"> · {{ lineLabel(choice) }}</ng-container><ng-container *ngIf="contexts[n]?.heading"> · {{ shortHeading(contexts[n].heading) }}</ng-container> · {{ lineCount(choice) }} · {{ pickedLabel(choice) }}</button>
                <div *ngIf="isOpen(choice, n)" class="merge-review-diff conflict-lines">
                    <div *ngFor="let line of contexts[n]?.before" class="context"><span class="merge-review-sign"> </span><span class="merge-review-text">{{ contextText(line) }}</span></div>
                    <ng-container *ngFor="let line of choice.lines">
                        <div *ngIf="isSame(line)"><span class="merge-review-sign"> </span><span class="merge-review-text">{{ sameText(line) }}</span></div>
                        <ng-container *ngIf="!isSame(line)">
                            <div *ngIf="!line.hasCurrent" class="del"><span class="merge-review-sign choice-sign" [title]="lineTitle" (click)="pickWholeLine(choice, line, 'current')">-</span><span class="merge-review-text"><span class="choice missing" tabindex="0" [class.picked]="isLinePicked(line, 'current')" (click)="pickWholeLine(choice, line, 'current')" (keydown.enter)="pickWholeLine(choice, line, 'current')">{{ noLineLabel }}</span></span></div>
                            <div *ngIf="line.hasCurrent" class="del"><span class="merge-review-sign choice-sign" [title]="lineTitle" (click)="pickWholeLine(choice, line, 'current')">-</span><span class="merge-review-text"><ng-container *ngFor="let s of line.segments"><span *ngIf="s.kind === 'same'">{{ s.text }}</span><span *ngIf="s.kind === 'choice' && s.current !== ''" class="changed choice" tabindex="0" [class.picked]="isPicked(s, 'current')" [class.touched]="touched === s && touchedSide === 'current'" (pointerdown)="pressStart($event)" (click)="pick(choice, s, 'current', $event)" (keydown.enter)="pick(choice, s, 'current', $event)">{{ s.current }}<sup *ngIf="order(s, 'current')">{{ order(s, 'current') }}</sup></span></ng-container></span></div>
                            <div *ngIf="line.hasOther" class="ins"><span class="merge-review-sign choice-sign" [title]="lineTitle" (click)="pickWholeLine(choice, line, 'other')">+</span><span class="merge-review-text"><ng-container *ngFor="let s of line.segments"><span *ngIf="s.kind === 'same'">{{ s.text }}</span><span *ngIf="s.kind === 'choice' && s.other !== ''" class="changed choice" tabindex="0" [class.picked]="isPicked(s, 'other')" [class.touched]="touched === s && touchedSide === 'other'" (pointerdown)="pressStart($event)" (click)="pick(choice, s, 'other', $event)" (keydown.enter)="pick(choice, s, 'other', $event)">{{ s.other }}<sup *ngIf="order(s, 'other')">{{ order(s, 'other') }}</sup></span></ng-container></span></div>
                            <div *ngIf="!line.hasOther" class="ins"><span class="merge-review-sign choice-sign" [title]="lineTitle" (click)="pickWholeLine(choice, line, 'other')">+</span><span class="merge-review-text"><span class="choice missing" tabindex="0" [class.picked]="isLinePicked(line, 'other')" (click)="pickWholeLine(choice, line, 'other')" (keydown.enter)="pickWholeLine(choice, line, 'other')">{{ noLineLabel }}</span></span></div>
                            <div class="result"><span class="merge-review-sign">=</span><span class="merge-review-text">{{ resultText(line) }}</span></div>
                        </ng-container>
                    </ng-container>
                    <div *ngFor="let line of contexts[n]?.after" class="context"><span class="merge-review-sign"> </span><span class="merge-review-text">{{ contextText(line) }}</span></div>
                    <button type="button" class="btn btn-link btn-xs show-in-text" (click)="showInText(choice)">{{ showInTextLabel }}</button>
                </div>
            </div>
        </ng-container>
        <p *ngIf="resolved" class="merge-review-message">{{ resolvedLabel }}</p>
        <p *ngIf="hasDiff && choices.length > 0" class="merge-review-diff-toggle">
            <button type="button" class="btn btn-link btn-xs" (click)="diffOpen = !diffOpen">{{ diffOpen ? hideDiffLabel : showDiffLabel }}</button>
        </p>
        <ng-container *ngIf="hasDiff && (choices.length === 0 || diffOpen)">
            <p class="merge-review-legend">
                <span class="del">{{ yoursLabel }}</span>
                <span class="ins">{{ savedLabel }}</span>
            </p>
            <pre class="merge-review-diff"><div *ngFor="let line of lines" [ngClass]="line.kind"><span class="merge-review-sign">{{ sign[line.kind] }}</span><span class="merge-review-text"><span *ngFor="let part of line.parts" [class.changed]="part.changed">{{ part.text }}</span></span></div></pre>
        </ng-container>
    `,
    styleUrls: ["./merge-review.component.scss"],
})
export class MergeReviewComponent implements OnChanges {
    // Why the save was returned to the editor, or why the panel is shown.
    @Input() message = "";
    // The text that the user saved.
    @Input() saved = "";
    // The merged text that is now in the editor.
    @Input() merged = "";
    // The editor text, whose conflict notes are shown for picking.
    @Input() text?: string;
    // Whether the editor shows line numbers, so that the notes tell theirs.
    @Input() lineNumbers = false;
    // Asks the editor to show the lines of a note.
    @Output() show = new EventEmitter<ILineRange>();
    // Asks the editor to save, for Ctrl+S in the panel.
    @Output() save = new EventEmitter<void>();
    // A click anywhere in the panel focuses it, so that Ctrl+S reaches it.
    @HostBinding("attr.tabindex") tabIndex = -1;
    // Asks the editor to replace its text with the picked versions.
    @Output() chosen = new EventEmitter<IConflictApply>();
    lines: IDiffLine[] = [];
    choices: IConflictChoice[] = [];
    // Whether the whole difference is shown under the conflicts, which
    // already show what matters.
    diffOpen = false;
    // Whether the difference has changed lines; texts that differ only in
    // white space that the diff ignores show none.
    hasDiff = false;
    // Where each note is in the text.
    contexts: INoteContext[] = [];
    // Whether the text had notes and has none left.
    resolved = false;
    // The part that a first touch showed; a second touch picks it.
    touched?: IChoiceSegment;
    touchedSide?: Side;
    private pressedAt = 0;
    sign = {same: " ", del: "-", ins: "+"};
    // The legend shows the line styles instead of naming colors, which
    // themes may change.
    yoursLabel = $localize`:@@mergeReviewYours:- your view`;
    savedLabel = $localize`:@@mergeReviewSaved:+ saved from others' changes`;
    currentLabel = $localize`:@@mergeReviewCurrent:- current version`;
    otherLabel = $localize`:@@mergeReviewOther:+ other version`;
    resultLabel = $localize`:@@mergeReviewResult:= result`;
    helpText = $localize`:@@mergeReviewConflictHelp:Click a highlighted part to pick it. Shift- or Ctrl-click, or a long touch, adds it after the parts picked, or takes it away. A click on - or + picks the whole line. On a touch screen, the first touch shows the part and the second picks it.`;
    allCurrentLabel = $localize`:@@mergeReviewAllCurrent:All current`;
    allOtherLabel = $localize`:@@mergeReviewAllOther:All other`;
    applyLabel = $localize`:@@mergeReviewApply:Put the picks in the editor`;
    lineTitle = $localize`:@@mergeReviewLineTitle:Pick the whole line`;
    lineRemovedLabel = $localize`:@@mergeReviewLineRemoved:(the line is left out)`;
    resolvedLabel = $localize`:@@mergeReviewResolved:No conflict notes are left. Check the text and save it.`;
    openAllLabel = $localize`:@@mergeReviewOpenAll:Open all`;
    closeAllLabel = $localize`:@@mergeReviewCloseAll:Close all`;
    showInTextLabel = $localize`:@@mergeReviewShowInText:Show in the text`;
    noLineLabel = $localize`:@@mergeReviewNoLine:(no line)`;
    showDiffLabel = $localize`:@@mergeReviewShowDiff:Show the whole difference`;
    hideDiffLabel = $localize`:@@mergeReviewHideDiff:Hide the whole difference`;
    // The number of the first notes that are open to begin with.
    defaultOpen = 2;

    ngOnChanges() {
        this.lines = diffLines(this.saved, this.merged);
        this.hasDiff = this.lines.some((line) => line.kind !== "same");
        if (this.text === undefined) {
            this.choices = [];
            this.contexts = [];
            return;
        }
        const hadNotes = this.choices.length > 0;
        this.choices = conflictChoices(this.text, this.choices);
        this.contexts = noteContexts(
            this.text.split("\n"),
            this.choices.map((c) => c.note)
        );
        this.resolved =
            this.choices.length === 0 && (hadNotes || this.resolved);
    }

    conflictTitle(n: number) {
        const total = this.choices.length;
        return $localize`:@@mergeReviewConflictTitle:Conflict ${
            n + 1
        }:number: of ${total}:total:`;
    }

    /**
     * Ctrl+S in the panel puts the picks in the editor and saves, as the
     * picks are what the user works on here.
     */
    @HostListener("keydown", ["$event"])
    saveKey(event: KeyboardEvent) {
        if (
            !(event.ctrlKey || event.metaKey) ||
            event.key.toLowerCase() !== "s"
        ) {
            return;
        }
        event.preventDefault();
        event.stopPropagation();
        if (this.choices.length > 0) {
            this.apply();
        }
        this.save.emit();
    }

    /** A block line is shown without its attributes, which are noise here. */
    contextText(line: string) {
        return /^#-\s*\{.*\}\s*$/.test(line) ? "#- …" : line;
    }

    /** Whether every part of a line is picked from the version alone. */
    isLinePicked(line: IChoiceLine, side: Side) {
        return line.segments.every(
            (s) =>
                s.kind === "same" ||
                (s.picks.length === 1 && s.picks[0] === side)
        );
    }

    lineLabel(choice: IConflictChoice) {
        const line = choice.note.start + 1;
        return $localize`:@@mergeReviewLineNumber:line ${line}:line:`;
    }

    /** A heading short enough for the title of a note. */
    shortHeading(heading = "") {
        const max = 40;
        return heading.length > max ? heading.slice(0, max - 1) + "…" : heading;
    }

    showInText(choice: IConflictChoice) {
        this.show.emit({start: choice.note.start, end: choice.note.end});
    }

    lineCount(choice: IConflictChoice) {
        const count = choice.lines.length;
        return count === 1
            ? $localize`:@@mergeReviewOneLine:1 line`
            : $localize`:@@mergeReviewLines:${count}:count: lines`;
    }

    /** Tells which version is picked, so that a closed note shows it. */
    pickedLabel(choice: IConflictChoice) {
        switch (pickedSide(choice)) {
            case "current":
                return $localize`:@@mergeReviewPickedCurrent:picked: current`;
            case "other":
                return $localize`:@@mergeReviewPickedOther:picked: other`;
            default:
                return $localize`:@@mergeReviewPickedMixed:picked: mixed`;
        }
    }

    isOpen(choice: IConflictChoice, n: number) {
        return choice.open ?? n < this.defaultOpen;
    }

    toggle(choice: IConflictChoice, n: number) {
        choice.open = !this.isOpen(choice, n);
    }

    anyClosed() {
        return this.choices.some((c, n) => !this.isOpen(c, n));
    }

    toggleAll() {
        const open = this.anyClosed();
        for (const choice of this.choices) {
            choice.open = open;
        }
    }

    isSame(line: IChoiceLine) {
        return line.segments.every((s) => s.kind === "same");
    }

    sameText(line: IChoiceLine) {
        return line.segments
            .map((s) => (s.kind === "same" ? s.text : ""))
            .join("");
    }

    resultText(line: IChoiceLine) {
        return lineResult(line) ?? this.lineRemovedLabel;
    }

    isPicked(segment: IChoiceSegment, side: Side) {
        return segment.picks.includes(side);
    }

    /** The place of a version among the picked ones, shown when both are. */
    order(segment: IChoiceSegment, side: Side) {
        return segment.picks.length > 1
            ? segment.picks.indexOf(side) + 1 || undefined
            : undefined;
    }

    pressStart(event: PointerEvent) {
        this.pressedAt = event.timeStamp;
    }

    pick(
        choice: IConflictChoice,
        segment: IChoiceSegment,
        side: Side,
        event: Event
    ) {
        const pointer = event as PointerEvent;
        const touch = pointer.pointerType === "touch";
        const longPress =
            touch && event.timeStamp - this.pressedAt >= LONG_PRESS_MS;
        if (
            touch &&
            !longPress &&
            (this.touched !== segment || this.touchedSide !== side)
        ) {
            // The first touch only shows what a second one would pick.
            this.touched = segment;
            this.touchedSide = side;
            return;
        }
        const keys = event as KeyboardEvent | MouseEvent;
        const add = keys.shiftKey || keys.ctrlKey || keys.metaKey || longPress;
        pickSegment(segment, side, add);
        this.touched = undefined;
        event.preventDefault();
    }

    pickWholeLine(choice: IConflictChoice, line: IChoiceLine, side: Side) {
        pickLine(line, side);
    }

    pickAll(side: Side) {
        for (const choice of this.choices) {
            choice.lines.forEach((line) => pickLine(line, side));
        }
    }

    apply() {
        if (this.text === undefined) {
            return;
        }
        this.chosen.emit({
            source: this.text,
            text: applyChoices(this.text, this.choices),
        });
    }
}

@NgModule({
    declarations: [MergeReviewComponent],
    imports: [BrowserModule],
})
export class MergeReviewModule implements DoBootstrap {
    ngDoBootstrap(appRef: ApplicationRef) {}
}

export const mergeReviewModule = createDowngradedModule((extraProviders) => {
    const platformRef = platformBrowserDynamic(extraProviders);
    return platformRef.bootstrapModule(MergeReviewModule);
});

doDowngrade(mergeReviewModule, "timMergeReview", MergeReviewComponent);
