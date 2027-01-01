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

/** The buttons of a group that has the value "default", as on the server. */
const DEFAULT_BUTTONS: IEditButton[] = [
    {action: "add_below", place: "level_last"},
    {action: "edit"},
    {action: "delete"},
];

/**
 * The buttons at the end of the text of an old block. Now the server adds the
 * buttons to the page.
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
        if (names.has(name)) {
            if (buttons === "default") {
                return {name, buttons: DEFAULT_BUTTONS};
            }
            if (Array.isArray(buttons)) {
                return {name, buttons};
            }
        }
    }
    return undefined;
}

function findButton(group: IButtonGroup | undefined, action: string) {
    return group?.buttons.find((b) => b.action === action);
}

/**
 * Removes the buttons from the end of the text of an old block.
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
 * Returns the start of the class that tells the level of a block. The server has
 * the same default in get_level_class.
 * @param group The group of the block.
 */
function getLevelClass(group: IButtonGroup) {
    return findButton(group, "add_below")?.level_class ?? `${group.name}Reply`;
}

/**
 * Returns the classes that an add_below button gives to the new block.
 * @param group The group of the block.
 */
function getAddedClasses(group: IButtonGroup): string[] {
    const classes = findButton(group, "add_below")?.classes;
    return classes?.match(/[^\s.]+/g) ?? [];
}

/**
 * Returns the classes for the blocks that are added to a block when it is
 * edited, so that they are on the same level as the block.
 * @param par The block.
 * @param group The group of the block.
 */
export function getClassesOfParts(par: ParContext, group: IButtonGroup) {
    const levelClass = getLevelClass(group);
    const classes = [
        `${levelClass}${getLevel(par, levelClass)}`,
        levelClass,
        group.name,
        ...getAddedClasses(group),
    ];
    return classes.filter((c) => par.getClasses().contains(c));
}

/**
 * Tells how a reply to a block is added.
 * @param par The block.
 * @param group The group of the block.
 * @returns The classes of the reply, the block that it is added below, and
 * whether that may be far from the block.
 */
export function getReplyPlace(par: ParContext, group: IButtonGroup) {
    const levelClass = getLevelClass(group);
    const level = getLevel(par, levelClass);
    const classes = [
        `${levelClass}${level + 1}`,
        levelClass,
        group.name,
        ...getAddedClasses(group),
    ];
    const isLast = findButton(group, "add_below")?.place === "level_last";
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
