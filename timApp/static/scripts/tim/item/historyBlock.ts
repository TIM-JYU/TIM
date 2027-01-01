import type {IController} from "angular";
import {timApp} from "tim/app";
import {$http} from "tim/util/ngimport";
import {copyToClipboard, to} from "tim/util/utils";

/**
 * Shows the text that a block had in a version of the document. The text is
 * loaded when it is opened for the first time.
 */
class HistoryBlockController implements IController {
    static $inject = ["$element"];
    private docId!: number;
    private parId!: string;
    private ver!: [number, number];
    private onShow!: () => void;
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
     * Shows the block in the editor of the whole document.
     */
    show() {
        this.close();
        this.onShow();
    }

    async toggled(event: Event) {
        const details = event.target as HTMLDetailsElement;
        if (!details.open || this.loading || this.text !== undefined) {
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

timApp.component("timHistoryBlock", {
    bindings: {
        docId: "<",
        parId: "<",
        ver: "<", // the version whose text is shown
        label: "<", // the text of the row that opens the block
        onShow: "&", // shows the block in the editor of the whole document
    },
    controller: HistoryBlockController,
    template: `
<details class="history-block" name="history-block" ng-on-toggle="$ctrl.toggled($event)"
         ng-keydown="$ctrl.keyPressed($event)">
    <summary title="Show the text of the block in version {{ $ctrl.ver.join('.') }}"
             aria-label="{{ $ctrl.label || 'Show the text of the block' }}">{{ $ctrl.label }}</summary>
    <div class="history-block-text">
        <tim-loading ng-if="$ctrl.loading"></tim-loading>
        <p ng-if="$ctrl.error">{{ $ctrl.error }}</p>
        <div ng-if="$ctrl.text !== undefined">
            <pre>{{ $ctrl.text }}</pre>
            <button type="button" class="btn btn-default btn-xs" ng-click="$ctrl.copy()">Copy</button>
            <button type="button" class="btn btn-default btn-xs history-show" ng-click="$ctrl.show()">Show in the full text</button>
            <button type="button" class="btn btn-default btn-xs history-close" ng-click="$ctrl.close()">Close</button>
        </div>
    </div>
</details>`,
});
