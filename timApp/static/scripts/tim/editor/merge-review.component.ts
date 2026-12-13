/**
 * Shows in the block editor why a save was returned to it, and what a merge
 * with changes saved meanwhile changed in the text that the user saved. It
 * also shows the two versions of a conflict left in the opened text.
 */
import type {ApplicationRef, DoBootstrap, OnChanges} from "@angular/core";
import {Component, Input, NgModule} from "@angular/core";
import {BrowserModule} from "@angular/platform-browser";
import {platformBrowserDynamic} from "@angular/platform-browser-dynamic";
import {createDowngradedModule, doDowngrade} from "tim/downgrade";
import type {IDiffLine} from "tim/editor/linediff";
import {diffLines} from "tim/editor/linediff";

@Component({
    selector: "tim-merge-review",
    template: `
        <p class="merge-review-message">{{ message }}</p>
        <p class="merge-review-legend">
            <span class="del">{{ conflict ? currentLabel : yoursLabel }}</span>
            <span class="ins">{{ conflict ? otherLabel : savedLabel }}</span>
        </p>
        <pre class="merge-review-diff"><div *ngFor="let line of lines" [ngClass]="line.kind"><span class="merge-review-sign">{{ sign[line.kind] }}</span><span class="merge-review-text"><span *ngFor="let part of line.parts" [class.changed]="part.changed">{{ part.text }}</span></span></div></pre>
    `,
    styleUrls: ["./merge-review.component.scss"],
})
export class MergeReviewComponent implements OnChanges {
    // Why the save was returned to the editor.
    @Input() message = "";
    // The text that the user saved.
    @Input() saved = "";
    // The merged text that is now in the editor.
    @Input() merged = "";
    // Whether saved and merged are instead the two versions of a conflict.
    @Input() conflict = false;
    lines: IDiffLine[] = [];
    sign = {same: " ", del: "-", ins: "+"};
    // The legend shows the line styles instead of naming colors, which
    // themes may change.
    yoursLabel = $localize`:@@mergeReviewYours:- your view`;
    savedLabel = $localize`:@@mergeReviewSaved:+ saved from others' changes`;
    currentLabel = $localize`:@@mergeReviewCurrent:- in force now`;
    otherLabel = $localize`:@@mergeReviewOther:+ other version of the conflict`;

    ngOnChanges() {
        this.lines = diffLines(this.saved, this.merged);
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
