import type {IEditorState} from "tim/editor/editorState";
import {selectionParams} from "tim/editor/editorState";
import type {
    IMacroDialogParams,
    IMacroQueryResult,
    MacroDialogComponent,
} from "tim/editor/macro-dialog.component";
import {angularDialog} from "tim/ui/angulardialog/dialog.service";
import {showMessageDialog} from "tim/ui/showMessageDialog";
import {$http} from "tim/util/ngimport";
import {to} from "tim/util/utils";

let current: MacroDialogComponent | undefined;

/**
 * Shows the value of the selected text, or of the macro at the cursor, and
 * where its macros are defined. Replaces the earlier dialog, if it is open.
 *
 * @param state The text of the editor and the selection in it.
 */
export async function showMacroDialog(state: IEditorState) {
    const r = await to(
        $http.post<IMacroQueryResult>(
            `/macroSource/${state.docId}`,
            selectionParams(state)
        )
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
        IMacroDialogParams,
        void,
        MacroDialogComponent
    >(dialog, {state, result: r.result.data});
}
