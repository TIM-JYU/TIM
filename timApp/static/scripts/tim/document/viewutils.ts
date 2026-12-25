import type {Coords} from "tim/util/utils";

export type MenuFunction = (e: MouseEvent, coords?: Coords) => unknown;

export interface IMenuFunctionEntry {
    func: MenuFunction;
    desc: string;
    show: boolean;
    closeAfter?: boolean;
    allowAsDefault?: boolean;
    spacingBefore?: number;
    // A label shown above the entry, for a group of entries.
    heading?: string;
    // The tooltip of the entry.
    title?: string;
    // Shows the entry as a radio button of the group, which chooses
    // instead of acting: func is called when it is picked, and the menu
    // stays open.
    choice?: {group: string; checked: boolean};
}

const isMac = /Mac|iPhone|iPad/.test(navigator.userAgent);

/**
 * Returns the tooltip of a menu entry that has a key: the entry and the
 * key in parentheses, with the keys of a Mac on a Mac.
 *
 * @param desc The text of the entry.
 * @param key The key, written with Ctrl, Alt and Shift.
 */
export function withKey(desc: string, key: string): string {
    const k = isMac
        ? key
              .replace(/Ctrl\+/g, "⌘")
              .replace(/Alt\+/g, "⌥")
              .replace(/Shift\+/g, "⇧")
        : key;
    return `${desc} (${k})`;
}

export type MenuFunctionList = IMenuFunctionEntry[];

export function getEmptyCoords() {
    return {left: 0, top: 0};
}

export interface ICtrlWithMenuFunctionEntry {
    getMenuEntry: () => IMenuFunctionEntry;
}
