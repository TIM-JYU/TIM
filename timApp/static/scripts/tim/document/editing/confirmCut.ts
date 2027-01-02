/**
 * Asks before blocks are cut, as a cut block is easy to miss: the key or
 * the menu entry may be hit by mistake. The question can be turned off
 * in this browser.
 */

import {showInputDialog} from "tim/ui/showInputDialog";
import {TimStorage, to2} from "tim/util/utils";
import * as t from "io-ts";

const dontAskStorage = new TimStorage("cutDontAsk", t.boolean);

/**
 * Asks whether to cut, unless asking was turned off.
 *
 * @param many Whether more than one block is cut.
 * @returns True if the blocks are to be cut.
 */
export async function confirmCut(many: boolean): Promise<boolean> {
    if (dontAskStorage.get() === true) {
        return true;
    }
    const dontAsk = $localize`:@@cutConfirmDontAsk:Do not ask again`;
    const r = await to2(
        showInputDialog<{selected: boolean[]}>({
            title: many
                ? $localize`:@@cutConfirmTitleMany:Cut the blocks?`
                : $localize`:@@cutConfirmTitle:Cut the block?`,
            text: $localize`:@@cutConfirmText:The cut blocks go to the TIM clipboard, not to that of the device: Paste or Ctrl+V brings them back.`,
            okText: $localize`:@@cutConfirmOk:Cut`,
            inputType: "checkbox",
            options: [dontAsk],
            // Keeps OK enabled while the box is not checked.
            defaultValue: "-",
            asyncContent: false,
        })
    );
    if (!r.ok) {
        return false;
    }
    if (r.result.selected[0]) {
        dontAskStorage.set(true);
    }
    return true;
}
