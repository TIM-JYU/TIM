import type {IEditButton} from "tim/document/IDocSettings";
import type {ParContext} from "tim/document/structure/parContext";
import {nextParContext} from "tim/document/structure/iteration";
import {documentglobals} from "tim/util/globals";
import {capitalizeFirstLetter} from "tim/util/utils";

/**
 * The buttons that the setting edit_buttons gives to the blocks that have a
 * class, for example to the messages of a chat.
 */
export interface IButtonGroup {
    name: string; // the class of the blocks
    buttons: IEditButton[];
}

/** The classes of the buttons in the text of a block by the action. */
const BUTTON_CLASSES: Record<string, string | undefined> = {
    add_below: "addBelow",
    edit: "editBlock",
    delete: "deleteBlock",
};

/**
 * The buttons at the end of a block. Old chat messages have the classes
 * editChat and deleteChat.
 */
const BUTTONS_AT_END =
    /\n\\\n(?:\[[^\]\n]*]\{\.timButton \.(?:addBelow|editBlock|deleteBlock|editChat|deleteChat)}\s*)+$/;

/**
 * Finds the button group of a block.
 * @param classes The classes of the block.
 * @returns The group, or undefined if the setting does not have any of them.
 */
export function getButtonGroup(
    classes: Iterable<string>
): IButtonGroup | undefined {
    const names = new Set(classes);
    const groups = documentglobals().docSettings.edit_buttons ?? {};
    for (const [name, buttons] of Object.entries(groups)) {
        if (names.has(name) && Array.isArray(buttons)) {
            return {name, buttons};
        }
    }
    return undefined;
}

function findButton(group: IButtonGroup | undefined, action: string) {
    return group?.buttons.find((b) => b.action === action);
}

/**
 * Returns the markdown of the buttons for the end of a block.
 * @param group The group of the block.
 */
export function getButtonsText(group: IButtonGroup) {
    let text = "";
    for (const button of group.buttons) {
        const buttonClass = BUTTON_CLASSES[button.action];
        if (buttonClass) {
            text += `[${button.text}]{.timButton .${buttonClass}}\n`;
        }
    }
    return "\n\\\n" + text;
}

/**
 * Removes the buttons from the end of the text of a block. They are found also
 * if the setting has been changed after the block was written.
 * @param text The text of the block.
 */
export function removeButtonsText(text: string) {
    return text.replace(BUTTONS_AT_END, "");
}

/**
 * Returns what is left of a deleted block.
 * @param group The group of the block, if any.
 * @returns The class and the text of the mark.
 */
export function getDeleteMark(group: IButtonGroup | undefined) {
    return {
        markClass: `deleted${capitalizeFirstLetter(group?.name ?? "block")}`,
        text: findButton(group, "delete")?.deleteText ?? $localize`Deleted`,
    };
}

/**
 * Returns the level of a block: 0 if it is not a reply.
 * @param par The block.
 * @param levelClass The start of the class that tells the level.
 */
function getLevel(par: ParContext, levelClass: string) {
    let level = 0;
    for (const c of par.getClasses()) {
        const end = c.substring(levelClass.length);
        if (c.startsWith(levelClass) && /^\d+$/.test(end)) {
            level = Math.max(level, parseInt(end, 10));
        }
    }
    return level;
}

/**
 * Tells how a reply to a block is added.
 * @param par The block.
 * @param group The group of the block.
 * @returns The classes of the reply, the block that it is added below, and
 * whether that may be far from the block.
 */
export function getReplyPlace(par: ParContext, group: IButtonGroup) {
    const button = findButton(group, "add_below");
    // The server has the same default in get_level_class.
    const levelClass = button?.level_class ?? `${group.name}Reply`;
    const level = getLevel(par, levelClass);
    const classes = [
        `${levelClass}${level + 1}`,
        levelClass,
        group.name,
        ...(button?.classes?.match(/[^\s.]+/g) ?? []),
    ];
    const isLast = button?.place === "level_last";
    let place = par;
    if (isLast) {
        let next = nextParContext(par);
        while (next && getLevel(next, levelClass) > level) {
            place = next;
            next = nextParContext(next);
        }
    }
    return {classes, place, isLast};
}
