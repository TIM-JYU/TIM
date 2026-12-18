/**
 * Shows in the block editor why a save was returned to it, and the text
 * about to be saved after a merge with changes saved meanwhile, each line
 * marked with whose change it is. For the conflict notes of the editor
 * text, it lets the user pick the versions word by word and puts the
 * result in the editor.
 */
import type {
    ApplicationRef,
    DoBootstrap,
    OnChanges,
    SimpleChanges,
} from "@angular/core";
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
import type {IOriginGap, IOriginLine, LineOrigin} from "tim/editor/lineorigin";
import {
    joinChangedLines,
    lineOrigins,
    withoutBlockIds,
    withoutUnchanged,
} from "tim/editor/lineorigin";
import type {IDiffPart} from "tim/editor/linediff";
import {pairParts} from "tim/editor/linediff";

/** A part of a summary line, with its style. */
interface ISummaryPart {
    text: string;
    classes: string;
}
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

/** A line of the text to be saved, or a gap for unchanged lines. */
interface ISummaryRow {
    parts: ISummaryPart[];
    sign: string;
    classes: string;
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
        <!-- Once the notes are resolved, the message about them is old. -->
        <p *ngIf="!resolved" class="merge-review-message">{{ message }}</p>
        <p *ngIf="resolved" class="merge-review-message merge-review-resolved">{{ resolvedLabel }}</p>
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
                <button class="timButton btn-xs" [disabled]="seenCount() === 0" (click)="apply()">{{ applyButtonLabel() }}</button>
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
                            <div *ngIf="line.hasCurrent" class="del"><span class="merge-review-sign choice-sign" [title]="lineTitle" (click)="pickWholeLine(choice, line, 'current')">-</span><span class="merge-review-text"><ng-container *ngFor="let s of line.segments"><span *ngIf="s.kind === 'same'">{{ s.text }}</span><span *ngIf="s.kind === 'choice' && s.current !== ''" class="choice" tabindex="0" [class.picked]="isPicked(s, 'current')" [class.touched]="touched === s && touchedSide === 'current'" (pointerdown)="pressStart($event)" (click)="pick(choice, s, 'current', $event)" (keydown.enter)="pick(choice, s, 'current', $event)"><span *ngFor="let part of segmentParts(s, 'current')" [class.changed]="part.changed">{{ part.text }}</span><sup *ngIf="order(s, 'current')">{{ order(s, 'current') }}</sup></span></ng-container></span></div>
                            <div *ngIf="line.hasOther" class="ins"><span class="merge-review-sign choice-sign" [title]="lineTitle" (click)="pickWholeLine(choice, line, 'other')">+</span><span class="merge-review-text"><ng-container *ngFor="let s of line.segments"><span *ngIf="s.kind === 'same'">{{ s.text }}</span><span *ngIf="s.kind === 'choice' && s.other !== ''" class="choice" tabindex="0" [class.picked]="isPicked(s, 'other')" [class.touched]="touched === s && touchedSide === 'other'" (pointerdown)="pressStart($event)" (click)="pick(choice, s, 'other', $event)" (keydown.enter)="pick(choice, s, 'other', $event)"><span *ngFor="let part of segmentParts(s, 'other')" [class.changed]="part.changed">{{ part.text }}</span><sup *ngIf="order(s, 'other')">{{ order(s, 'other') }}</sup></span></ng-container></span></div>
                            <div *ngIf="!line.hasOther" class="ins"><span class="merge-review-sign choice-sign" [title]="lineTitle" (click)="pickWholeLine(choice, line, 'other')">+</span><span class="merge-review-text"><span class="choice missing" tabindex="0" [class.picked]="isLinePicked(line, 'other')" (click)="pickWholeLine(choice, line, 'other')" (keydown.enter)="pickWholeLine(choice, line, 'other')">{{ noLineLabel }}</span></span></div>
                            <div class="result"><span class="merge-review-sign">=</span><span class="merge-review-text">{{ resultText(line) }}</span></div>
                        </ng-container>
                    </ng-container>
                    <div *ngFor="let line of contexts[n]?.after" class="context"><span class="merge-review-sign"> </span><span class="merge-review-text">{{ contextText(line) }}</span></div>
                    <button type="button" class="btn btn-link btn-xs show-in-text" (click)="showInText(choice)">{{ showInTextLabel }}</button>
                    <button type="button" class="btn btn-link btn-xs apply-one" (click)="applyOne(choice)">{{ applyOneLabel }}</button>
                </div>
            </div>
        </ng-container>
        <p *ngIf="summary.length > 0 && choices.length > 0" class="merge-review-diff-toggle">
            <button type="button" class="btn btn-link btn-xs" (click)="diffOpen = !diffOpen">{{ diffOpen ? hideSummaryLabel : showSummaryLabel }}</button>
        </p>
        <ng-container *ngIf="summary.length > 0 && (choices.length === 0 || diffOpen)">
            <p class="merge-review-legend">
                {{ summaryCaption }}
                <span *ngFor="let origin of legend" [ngClass]="'origin-' + origin">{{ originLabels[origin] }}</span>
                <span *ngIf="anyRemoved" class="removed">{{ removedLabel }}</span>
            </p>
            <pre class="merge-review-diff merge-review-summary"><div *ngFor="let row of summary" [ngClass]="row.classes"><span class="merge-review-sign">{{ row.sign }}</span><span class="merge-review-text"><span *ngFor="let part of row.parts" [ngClass]="part.classes">{{ part.text }}</span></span></div></pre>
        </ng-container>
    `,
    styleUrls: ["./merge-review.component.scss"],
})
export class MergeReviewComponent implements OnChanges {
    // Why the save was returned to the editor, or why the panel is shown.
    @Input() message = "";
    // The text that the user saved, as others saved it and as the editor
    // loaded it, for telling whose each line of the editor text is; none
    // when the panel is not for a merge.
    @Input() mine?: string;
    @Input() theirs?: string;
    @Input() base?: string;
    // The editor text, which is about to be saved and whose conflict notes
    // are shown for picking.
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
    choices: IConflictChoice[] = [];
    // The text to be saved, with the picks of the conflicts; empty if no
    // line is changed.
    summary: ISummaryRow[] = [];
    // The origins that the summary shows, for its legend.
    legend: LineOrigin[] = [];
    anyRemoved = false;
    // Whether the text to be saved is shown under the conflicts, which
    // already show what matters.
    diffOpen = false;
    // Where each note is in the text.
    contexts: INoteContext[] = [];
    // Whether the text had notes and has none left.
    resolved = false;
    // The part that a first touch showed; a second touch picks it.
    touched?: IChoiceSegment;
    touchedSide?: Side;
    private pressedAt = 0;
    // The legend shows the line styles instead of naming colors, which
    // themes may change.
    summaryCaption = $localize`:@@mergeReviewSummary:The text to be saved:`;
    originLabels: Record<LineOrigin, string> = {
        same: "",
        mine: $localize`:@@mergeReviewOriginMine:your change`,
        theirs: $localize`:@@mergeReviewOriginTheirs:change by others`,
        edited: $localize`:@@mergeReviewOriginEdited:edited after the merge`,
    };
    removedLabel = $localize`:@@mergeReviewRemoved:struck out: removed`;
    currentLabel = $localize`:@@mergeReviewCurrent:- current version`;
    otherLabel = $localize`:@@mergeReviewOther:+ other version`;
    resultLabel = $localize`:@@mergeReviewResult:= result`;
    helpText = $localize`:@@mergeReviewConflictHelp:Click a highlighted part to pick it. Shift- or Ctrl-click, or a long touch, adds it after the parts picked, or takes it away. A click on - or + picks the whole line. On a touch screen, the first touch shows the part and the second picks it.`;
    allCurrentLabel = $localize`:@@mergeReviewAllCurrent:All current`;
    allOtherLabel = $localize`:@@mergeReviewAllOther:All other`;
    applyLabel = $localize`:@@mergeReviewApply:Put the picks in the editor`;
    applyOneLabel = $localize`:@@mergeReviewApplyOne:Put this in the editor`;
    lineTitle = $localize`:@@mergeReviewLineTitle:Pick the whole line`;
    lineRemovedLabel = $localize`:@@mergeReviewLineRemoved:(the line is left out)`;
    resolvedLabel = $localize`:@@mergeReviewResolved:The conflicts are resolved. Check the text and save it.`;
    openAllLabel = $localize`:@@mergeReviewOpenAll:Open all`;
    closeAllLabel = $localize`:@@mergeReviewCloseAll:Close all`;
    showInTextLabel = $localize`:@@mergeReviewShowInText:Show in the text`;
    noLineLabel = $localize`:@@mergeReviewNoLine:(no line)`;
    showSummaryLabel = $localize`:@@mergeReviewShowSummary:Show the text to be saved`;
    hideSummaryLabel = $localize`:@@mergeReviewHideSummary:Hide the text to be saved`;
    // The marked parts of the versions of conflict parts, which do not
    // change while the parts are shown.
    private partCache = new WeakMap<
        IChoiceSegment,
        [IDiffPart[], IDiffPart[]]
    >();
    // The number of the first notes that are open to begin with.
    defaultOpen = 2;

    ngOnChanges(changes: SimpleChanges) {
        if (changes.message && !changes.message.firstChange) {
            // A new message, such as an error of a save, is shown even if
            // the notes were resolved.
            this.resolved = false;
        }
        if (this.text === undefined) {
            this.choices = [];
            this.contexts = [];
        } else {
            const hadNotes = this.choices.length > 0;
            this.choices = conflictChoices(this.text, this.choices);
            this.contexts = noteContexts(
                this.text.split("\n"),
                this.choices.map((c) => c.note)
            );
            this.resolved =
                this.choices.length === 0 && (hadNotes || this.resolved);
        }
        this.updateSummary();
    }

    /**
     * Shows the text that a save would send, the picks of the conflicts
     * applied, with whose change each line is.
     */
    private updateSummary() {
        if (
            this.text === undefined ||
            this.mine === undefined ||
            this.theirs === undefined
        ) {
            this.summary = [];
            return;
        }
        const result =
            this.choices.length > 0
                ? applyChoices(this.text, this.choices)
                : this.text;
        const lines = lineOrigins(result, {
            mine: this.mine,
            theirs: this.theirs,
            base: this.base,
        });
        if (lines.every((l) => !l.removed && l.origin === "same")) {
            this.summary = [];
            return;
        }
        const shown = new Set(lines.map((l) => l.origin));
        this.legend = (["mine", "theirs", "edited"] as const).filter((o) =>
            shown.has(o)
        );
        const joined = joinChangedLines(lines);
        this.anyRemoved = joined.some(
            (l) => l.removed || l.inline?.some((p) => p.kind === "del")
        );
        this.summary = withoutUnchanged(joined).map((row) =>
            this.summaryRow(row)
        );
    }

    private summaryRow(row: IOriginLine | IOriginGap): ISummaryRow {
        if ("skipped" in row) {
            const count = row.skipped;
            const text = $localize`:@@mergeReviewUnchanged:… ${count}:count: unchanged lines …`;
            return {
                parts: [{text, classes: ""}],
                sign: " ",
                classes: "gap",
            };
        }
        return {
            parts: row.inline?.map((p) => ({
                text: p.text,
                classes: {same: "", del: "changed deleted", ins: "changed"}[
                    p.kind
                ],
            })) ?? [{text: row.text, classes: ""}],
            sign: row.removed
                ? "-"
                : row.inline
                ? "~"
                : row.origin === "same"
                ? " "
                : "+",
            classes: `origin-${row.origin}${row.removed ? " removed" : ""}`,
        };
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

    /**
     * A block line is shown without its attributes, which are noise here,
     * and a heading without its ID and the conflict class.
     */
    contextText(line: string) {
        const text = withoutBlockIds(line);
        return /^#-\s*\{.*\}\s*$/.test(text) ? "#- …" : text;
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
        heading = withoutBlockIds(heading);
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

    /**
     * The parts of a version of a conflict part, the ones that differ from
     * the other version marked, down to the characters of a word.
     */
    segmentParts(segment: IChoiceSegment, side: Side): IDiffPart[] {
        let parts = this.partCache.get(segment);
        if (!parts) {
            parts = pairParts(segment.current, segment.other);
            this.partCache.set(segment, parts);
        }
        return side === "current" ? parts[0] : parts[1];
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
        choice.picked = true;
        this.touched = undefined;
        event.preventDefault();
        this.updateSummary();
    }

    pickWholeLine(choice: IConflictChoice, line: IChoiceLine, side: Side) {
        pickLine(line, side);
        choice.picked = true;
        this.updateSummary();
    }

    pickAll(side: Side) {
        for (const choice of this.choices) {
            choice.lines.forEach((line) => pickLine(line, side));
            choice.picked = true;
        }
        this.updateSummary();
    }

    /**
     * The notes that the user has seen, open or picked from; the others are
     * not applied, as their picks are only the default.
     */
    private seenChoices() {
        return this.choices.filter((c, n) => this.isOpen(c, n) || c.picked);
    }

    seenCount() {
        return this.seenChoices().length;
    }

    applyButtonLabel() {
        const seen = this.seenCount();
        const total = this.choices.length;
        return seen === total
            ? this.applyLabel
            : $localize`:@@mergeReviewApplySeen:Put the opened ones in the editor (${seen}:seen: of ${total}:total:)`;
    }

    /** Puts the picks of the notes seen in the editor. */
    apply() {
        this.applyNotes(this.seenChoices());
    }

    /** Puts the picks of one note in the editor, the others left as they are. */
    applyOne(choice: IConflictChoice) {
        this.applyNotes([choice]);
    }

    private applyNotes(choices: IConflictChoice[]) {
        if (this.text === undefined || choices.length === 0) {
            return;
        }
        this.chosen.emit({
            source: this.text,
            text: applyChoices(this.text, choices),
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
