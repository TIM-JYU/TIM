import type {IController} from "angular";
import {timApp} from "tim/app";
import {$http} from "tim/util/ngimport";
import {copyToClipboard, to} from "tim/util/utils";

/**
 * The id of a block in the document history. It opens the text that the block
 * had in a version and the actions for the block. The text is loaded when it is
 * opened for the first time.
 */
class HistoryBlockController implements IController {
    static $inject = ["$element"];
    private docId!: number;
    private parId!: string;
    private ver!: [number, number];
    private isCurrent!: () => boolean;
    private onHistory!: () => void;
    private onShow!: () => void;
    private current = false;
    private text?: string;
    private error?: string;
    private loading = false;

    constructor(private element: JQLite) {}

    /**
     * Forgets the text when the row of the table gets another block.
     */
    $onChanges() {
        this.text = undefined;
        this.error = undefined;
        this.close();
    }

    close() {
        const details = this.element[0].querySelector("details");
        if (details) {
            details.open = false;
        }
    }

    /**
     * Closes the text with Esc.
     * @param event The event of the key.
     */
    keyPressed(event: KeyboardEvent) {
        if (event.key === "Escape") {
            this.close();
        }
    }

    /**
     * Searches all the changes of the block.
     */
    showHistory() {
        this.close();
        this.onHistory();
    }

    /**
     * Shows the block in the editor of the whole document.
     */
    show() {
        this.close();
        this.onShow();
    }

    async toggled(event: Event) {
        const details = event.target as HTMLDetailsElement;
        if (!details.open) {
            return;
        }
        this.current = this.isCurrent();
        if (this.loading || this.text !== undefined) {
            return;
        }
        const url = `/changelog/${this.docId}/block/${
            this.parId
        }/${this.ver.join("/")}`;
        this.loading = true;
        this.error = undefined;
        const r = await to($http.get<{text: string}>(url));
        this.loading = false;
        if (r.ok) {
            this.text = r.result.data.text;
        } else {
            this.error = r.result.data.error;
        }
    }

    copy() {
        copyToClipboard(this.text ?? "");
    }
}

const NOT_CURRENT = "The block is not in the current text of the document";

timApp.component("timHistoryBlock", {
    bindings: {
        docId: "<",
        docPath: "<",
        parId: "<",
        ver: "<", // the version whose text is shown
        change: "<?", // the version that the change of the row made, if any
        previous: "<?", // the version before the change, if any
        isCurrent: "&", // whether the block is in the current text
        onHistory: "&", // searches all the changes of the block
        onShow: "&", // shows the block in the editor of the whole document
    },
    controller: HistoryBlockController,
    template: `
<details class="history-block" name="history-block" ng-on-toggle="$ctrl.toggled($event)"
         ng-keydown="$ctrl.keyPressed($event)">
    <summary title="Show the text of the block in version {{ $ctrl.ver.join('.') }} and the actions for it">{{ $ctrl.parId }}</summary>
    <div class="history-block-text">
        <div class="history-block-actions">
            <button type="button" class="btn btn-default btn-xs history-copy"
                    title="Copy the text of the block"
                    ng-disabled="$ctrl.text === undefined"
                    ng-click="$ctrl.copy()">Copy</button>
            <button type="button" class="btn btn-default btn-xs history-par"
                    title="Search all the changes of this block"
                    ng-click="$ctrl.showHistory()">Par history</button>
            <button type="button" class="btn btn-default btn-xs history-show"
                    title="{{ $ctrl.current ? 'Go to the block in the editor of the full document on this page' : '${NOT_CURRENT}' }}"
                    ng-disabled="!$ctrl.current"
                    ng-click="$ctrl.show()">Show in manage editor</button>
            <a ng-if="$ctrl.change && $ctrl.previous" class="btn btn-default btn-xs history-version" target="_blank"
               title="Compare version {{ $ctrl.change.join('.') }} with the version before it, in a new tab"
               href="/version/{{ $ctrl.docId }}/{{ $ctrl.change.join('/') }}?compare={{ $ctrl.previous.join('.') }}">Show change</a>
            <a ng-if="!$ctrl.change || !$ctrl.previous" class="btn btn-default btn-xs history-version" target="_blank"
               title="Show the whole document in version {{ $ctrl.ver.join('.') }}, in a new tab"
               href="/version/{{ $ctrl.docId }}/{{ $ctrl.ver.join('/') }}">Show version</a>
            <a ng-if="$ctrl.current" class="btn btn-default btn-xs history-view" target="_blank"
               title="Go to the block on the page of the document, in a new tab. Settings and hidden blocks may not be seen there."
               href="/view/{{ $ctrl.docPath }}#{{ $ctrl.parId }}">Open in TIM</a>
            <button ng-if="!$ctrl.current" type="button" class="btn btn-default btn-xs history-view" disabled
                    title="${NOT_CURRENT}">Open in TIM</button>
            <button type="button" class="btn btn-default btn-xs history-close" title="Close (Esc)"
                    aria-label="Close" ng-click="$ctrl.close()">&times;</button>
        </div>
        <tim-loading ng-if="$ctrl.loading"></tim-loading>
        <p ng-if="$ctrl.error">{{ $ctrl.error }}</p>
        <pre ng-if="$ctrl.text !== undefined">{{ $ctrl.text }}</pre>
    </div>
</details>`,
});
