import type {SelectionRange} from "tim/editor/BaseParEditor";
import {getUrlParamsJSON, getViewName} from "tim/util/utils";

/**
 * What the dialogs about the text of the editor need to know of the editor.
 */
export interface IEditorState {
    docId: number;
    text: string;
    selection: SelectionRange;
    // Whether an area is being edited, instead of one block.
    area: boolean;
    // The id of the block being edited, if it exists already.
    parId?: string;
}

/**
 * Returns the parameters of the routes that handle the selected text.
 */
export function selectionParams(state: IEditorState) {
    const [start, end] = state.selection;
    return {
        before: state.text.substring(0, start),
        selected: state.text.substring(start, end),
        after: state.text.substring(end),
        area: state.area,
        par: state.parId,
        urlmacros: getUrlParamsJSON(),
        view: getViewName(),
    };
}
