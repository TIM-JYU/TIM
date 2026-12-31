import $ from "jquery";
import type {Paragraph} from "tim/document/structure/paragraph";
import {Area} from "tim/document/structure/area";
import type {ParContext} from "tim/document/structure/parContext";
import {enumPars} from "tim/document/structure/iteration";
import {DerefOption} from "tim/document/structure/derefOption";
import {getParContainerElem} from "tim/document/structure/create";
import type {IItem} from "tim/item/IItem";
import type {IRights} from "tim/user/IRights";
import {isInViewport} from "tim/util/utils";
import {isDocumentGlobals, someglobals} from "tim/util/globals";
import {Users} from "tim/user/userService";

export function getElementByParId(id: string) {
    return $("#" + id);
}

/**
 * Adds an element to the paragraph margin.
 * @param par - Paragraph where the element will be added
 * @param el - Element to add
 */
export function addElementToParagraphMargin(par: ParContext, el: Element) {
    const container = par.getNotesContainer();
    container.appendChild(el);
}

/**
 * The rights that an edit attribute or the setting parAuthorOnlyEdit can name.
 */
const EDIT_RIGHTS = new Map<string, (rights: IRights) => boolean>([
    ["view", () => true], // The user sees the paragraph already.
    ["copy", (r) => r.copy],
    ["edit", (r) => r.editable],
    ["see_answers", (r) => r.see_answers],
    ["teacher", (r) => r.teacher],
    ["manage", (r) => r.manage],
    ["owner", (r) => r.owner],
]);

/**
 * Checks if the user has one of the listed rights or groups.
 * The server has the same rule in matches_edit_rule.
 * @param item - The item whose rights are checked
 * @param rule - Names of rights and groups separated by commas
 * @returns true if one of them matches. The owner matches always.
 */
function matchesEditRule(item: IItem, rule: string) {
    if (item.rights.owner) {
        return true;
    }
    const groups = Users.getCurrent().groups;
    return rule
        .split(",")
        .map((s) => s.trim())
        .some((name) => {
            const right = EDIT_RIGHTS.get(name);
            return right
                ? right(item.rights)
                : groups.some((g) => g.name === name);
        });
}

/**
 * Gives the setting parAuthorOnlyEdit in the form of an edit attribute.
 * @returns names of rights and groups, or undefined if the setting is not used
 */
function getAuthorOnlyRule() {
    const globals = someglobals();
    const value = isDocumentGlobals(globals)
        ? globals.docSettings.parAuthorOnlyEdit
        : undefined;
    if (!value || (Array.isArray(value) && value.length === 0)) {
        return undefined;
    }
    return value === true ? "owner" : value.toString();
}

/**
 * Checks if the user can edit the paragraph based on the
 * edit attribute and document settings.
 * User can edit if
 *   - he is owner of the document
 *   - the edit attribute lists a right or a group that the user has
 *   - document is set to parAuthorOnlyEdit and the user
 *     is an author of the paragraph
 *   - the paragraph has no edit attribute, and the user has a right
 *     or a group that parAuthorOnlyEdit lists, or the normal edit
 *     right if parAuthorOnlyEdit is not set
 * @param item - The item containing the paragraph
 * @param par - The paragraph context to check
 * @returns true if the user can edit the paragraph, false otherwise
 */
export function canEditPar(item: IItem, par: ParContext) {
    const ownRule = par.par.attrs.edit;
    if (matchesEditRule(item, ownRule ?? "owner")) {
        return true;
    }
    const authorRule = getAuthorOnlyRule();
    const authors =
        authorRule !== undefined ? par.getAuthorInfo()?.usernames : undefined;
    if (authors?.includes(Users.getCurrent().name)) {
        return true;
    }
    if (ownRule !== undefined) {
        return false;
    }
    if (authorRule !== undefined && authors) {
        return matchesEditRule(item, authorRule);
    }
    return item.rights.editable;
}

/**
 * Checks if the edit and delete links of a chat message are for the user.
 * The server has the same rule in can_edit_chat_message.
 * @param item - The item containing the message
 * @param par - The paragraph context of the message
 * @returns true if the user can edit the message. If nothing limits the
 * editing, only the authors and the teachers can use the links.
 */
export function canEditChatMessage(item: IItem, par: ParContext) {
    if (getAuthorOnlyRule() !== undefined || par.par.attrs.edit !== undefined) {
        return canEditPar(item, par);
    }
    const authors = par.getAuthorInfo()?.usernames;
    return (
        item.rights.teacher ||
        (authors?.includes(Users.getCurrent().name) ?? false)
    );
}

export function canSeeSource(item: IItem, par: ParContext) {
    if (item.rights.copy) {
        return true;
    }
    const attrs = par.par.attrs;
    return !(attrs.plugin || attrs.defaultplugin);
}

export const EDITOR_CLASS = "editorArea";
export const EDITOR_CLASS_DOT = "." + EDITOR_CLASS;

/**
 * Save currently viewed paragraph hash to browser history to make the browser
 * come back there when returning to the document.
 */
export function saveCurrentScreenPar() {
    if (!getParContainerElem()) {
        return;
    }
    let par;
    for (const p of enumPars(DerefOption.NoDeref)) {
        if (!isInViewport(p.htmlElement, true)) {
            continue;
        }
        const d = p.parent;
        if (d instanceof Area && d.collapse?.isCollapsed()) {
            continue;
        }
        if (!p.preamblePath) {
            par = p;
            break;
        }
    }
    if (par) {
        // Don't replace if the hash is going to stay the same.
        let hash = getParAnchor(par);
        if (hash == null) {
            hash = "";
        }
        if (location.hash !== hash) {
            const url = `${location.protocol}//${location.host}${location.pathname}${location.search}${hash}`;
            window.history.replaceState(undefined, document.title, url);
        }
    }
}

/**
 * Get paragraph header hash if available, otherwise use the id as hash.
 */
export function getParAnchor(par: Paragraph) {
    const headerlink = par.htmlElement.querySelector(".headerlink > a");
    if (headerlink) {
        return headerlink.getAttribute("href");
    }
    return `#${par.id}`;
}

/**
 * A block that cites the paragraph. A path works also in another TIM that has
 * the document in the same path; an id survives moving and renaming.
 */
export function getCitePar(doc: number | string, par: ParContext) {
    return `#- {rd="${doc}" rl="no" rp="${par.originalPar.id}"}`;
}
