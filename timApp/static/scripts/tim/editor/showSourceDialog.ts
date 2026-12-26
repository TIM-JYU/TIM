import type {IEditorState} from "tim/editor/editorState";
import type {
    ISourceDialogParams,
    SourceDialogComponent,
} from "tim/editor/source-dialog.component";
import {angularDialog} from "tim/ui/angulardialog/dialog.service";

let current: SourceDialogComponent | undefined;

/**
 * Shows the blocks at the cursor or in the selection as they are after
 * expanding the macros. The dialog can be left open beside the editor.
 *
 * @param getState Gives the present state of the editor, or undefined after
 * the editor is closed.
 */
export async function showSourceDialog(
    getState: () => IEditorState | undefined
) {
    const {SourceDialogComponent: dialog} = await import(
        "tim/editor/source-dialog.component"
    );
    if (current && !current.isClosed()) {
        current.close();
    }
    current = await angularDialog.open<
        ISourceDialogParams,
        void,
        SourceDialogComponent
    >(dialog, {getState});
}
