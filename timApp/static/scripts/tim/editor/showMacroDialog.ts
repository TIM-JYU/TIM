import type {SelectionRange} from "tim/editor/BaseParEditor";
import type {
    IMacroQueryResult,
    MacroDialogComponent,
} from "tim/editor/macro-dialog.component";
import {angularDialog} from "tim/ui/angulardialog/dialog.service";
import {showMessageDialog} from "tim/ui/showMessageDialog";
import {$http} from "tim/util/ngimport";
import {getUrlParamsJSON, to} from "tim/util/utils";

let current: MacroDialogComponent | undefined;

/**
 * Shows the value of the selected text, or of the macro at the cursor, and
 * where its macros are defined. Replaces the earlier dialog, if it is open.
 *
 * @param docId The document that is being edited.
 * @param text The text of the editor.
 * @param selection The start and the end of the selection in the text.
 */
export async function showMacroDialog(
    docId: number,
    text: string,
    [start, end]: SelectionRange
) {
    const r = await to(
        $http.post<IMacroQueryResult>(`/macroSource/${docId}`, {
            before: text.substring(0, start),
            selected: text.substring(start, end),
            after: text.substring(end),
            urlmacros: getUrlParamsJSON(),
        })
    );
    if (!r.ok) {
        await showMessageDialog(r.result.data.error);
        return;
    }
    const {MacroDialogComponent: dialog} = await import(
        "tim/editor/macro-dialog.component"
    );
    if (current && !current.isClosed()) {
        current.close();
    }
    current = await angularDialog.open<
        {docId: number; result: IMacroQueryResult},
        void,
        MacroDialogComponent
    >(dialog, {docId, result: r.result.data});
}
