/**
 * Keys for moving between the blocks of a document and for working with a
 * selection of blocks, so that the menu of a block is not needed for them:
 *
 * - Alt+Down and Alt+Up move to the next and previous block. Shift+Alt
 *   starts a selection; while there is one, Alt with an arrow extends or
 *   shrinks it, as clicks do after Start selection.
 * - Shift+F10 or the context menu key opens the menu of the block; in the
 *   menu the arrows move between its entries.
 * - Alt+Enter adds a block above the block, Shift+Alt+Enter below it, and
 *   Alt+N opens a comment or note of it.
 * - Ctrl+C, Ctrl+X: copy or cut the selection, or without one the block;
 *   Ctrl+V: paste at the block.
 * - Ctrl+A selects all the blocks of the page while there is a selection;
 *   without one it selects all text as usual.
 * - Alt+A creates an area of the selection, Ctrl+E edits the selection, or
 *   without one the block, and Esc cancels the selection.
 *
 * The keys do nothing while the focus is in a field or the editor is open,
 * and Ctrl+C and Ctrl+X copy text as usual when text is selected.
 */

import {watchEditMode} from "tim/document/editing/editmode";
import {getMinimalUnbrokenSelection} from "tim/document/editing/unbrokenSelection";
import {SelectionUpdateType} from "tim/document/editing/editing";
import {ParSelection} from "tim/document/editing/parSelection";
import {UserSelection} from "tim/document/editing/userSelection";
import {tryCreateParContextOrHelp} from "tim/document/structure/create";
import {ParContext} from "tim/document/structure/parContext";
import type {ViewCtrl} from "tim/document/viewctrl";
import {documentglobals} from "tim/util/globals";

/**
 * Tells whether the focus is in an element that takes the keys itself.
 */
function inField(el: Element | null): boolean {
    return (
        el instanceof HTMLInputElement ||
        el instanceof HTMLTextAreaElement ||
        el instanceof HTMLSelectElement ||
        (el instanceof HTMLElement && el.isContentEditable)
    );
}

/**
 * Returns the visible blocks of the document in their order, leaving out
 * those that cannot be acted on, as the blocks of a preamble.
 */
function blocks(): HTMLElement[] {
    return Array.from(
        document.querySelectorAll<HTMLElement>("#pars .par")
    ).filter((p) => {
        if (
            p.id === "HELP_PAR" ||
            p.querySelector(":scope > .parContent") == null ||
            p.offsetParent == null
        ) {
            return false;
        }
        const ctx = tryCreateParContextOrHelp(p);
        return ctx instanceof ParContext && ctx.isActionable();
    });
}

/**
 * Tells whether the focus is in the menu of a block, whose functions the
 * keys of a selection also run.
 */
function inBlockMenu(el: Element | null): boolean {
    return el?.closest("tim-popup-menu-dialog") != null;
}

/**
 * Tells whether the focus is in a dialog, whose keys are its own; the menu
 * of a block is not counted.
 */
function inDialog(el: Element | null): boolean {
    return (
        !inBlockMenu(el) &&
        el?.closest("[role=dialog], .modal, tim-dialog-frame") != null
    );
}

/**
 * Tells whether the focus is on a block itself or on no element, not on
 * an element inside a block, as one of a plugin, that may use the keys of
 * copying and pasting itself.
 */
function onBlockOrPage(el: Element | null): boolean {
    return (
        el == null ||
        el === document.body ||
        inBlockMenu(el) ||
        el.matches(".par, .parContent, .editline")
    );
}

// When a key last opened the menu of a block. The browser opens its own
// menu with a contextmenu event after the key, which keydown cannot stop.
let keyMenuOpenedAt = 0;
const KEY_MENU_MS = 1000;

document.addEventListener(
    "contextmenu",
    (ev) => {
        if (Date.now() - keyMenuOpenedAt < KEY_MENU_MS) {
            keyMenuOpenedAt = 0;
            ev.preventDefault();
        }
    },
    true
);

/**
 * Opens the menu of a block at a right click, as many look for editing
 * there. The menu of the browser stays where it is useful: with Shift,
 * when text is selected, on links, images and media, in fields, editors
 * and frames, and outside the blocks.
 *
 * @returns True if the menu of the block was opened.
 */
export function handleBlockContextMenu(
    vctrl: ViewCtrl,
    ev: MouseEvent
): boolean {
    if (ev.shiftKey || ev.defaultPrevented) {
        return false;
    }
    const block = menuBlockAt(ev.target);
    if (!block) {
        return false;
    }
    ev.preventDefault();
    openBlockMenu(vctrl, ev, block);
    return true;
}

/**
 * Returns the block whose menu a right click or a tap with two fingers at
 * an element opens, or undefined if the menu of the browser is better
 * there.
 */
function menuBlockAt(target: EventTarget | null): ParContext | undefined {
    if (
        !(target instanceof Element) ||
        (window.getSelection()?.toString() ?? "") !== "" ||
        inField(target) ||
        inDialog(target) ||
        target.closest(
            "a, img, video, audio, iframe, canvas, svg, .ace_editor, [contenteditable]"
        ) != null ||
        !target.closest("#pars")
    ) {
        return undefined;
    }
    const block = blockOf(target);
    return block?.isActionable() ? block : undefined;
}

/**
 * Opens the menu of a block at a click, with the functions of the
 * selection if there is one.
 */
function openBlockMenu(vctrl: ViewCtrl, ev: MouseEvent, block: ParContext) {
    const selection = vctrl.editingHandler.selection;
    if (
        selection &&
        vctrl.item.rights.editable &&
        documentglobals().editMode == null
    ) {
        // The functions of a selection are among those of the edit mode.
        watchEditMode("par");
    }
    void vctrl.closePopupIfOpen();
    vctrl.parmenuHandler.showOptionsWindow(ev, block);
}

// A tap with two fingers, which opens the menu of a block on a touch
// screen as a right click does with a mouse.
const TAP_MS = 400;
const TAP_MOVE_PX = 10;
let tap:
    | {
          start: number;
          target: EventTarget | null;
          points: Array<{x: number; y: number}>;
      }
    | undefined;

/**
 * Follows the touches of the page and opens the menu of a block at a tap
 * with two fingers. Fingers that move are a pinch zoom, which stays.
 */
export function watchTwoFingerTap(vctrl: ViewCtrl) {
    const pointsOf = (ev: TouchEvent) =>
        Array.from(ev.touches).map((t) => ({x: t.clientX, y: t.clientY}));
    document.addEventListener(
        "touchstart",
        (ev) => {
            if (ev.touches.length === 2) {
                tap = {
                    start: Date.now(),
                    target: ev.touches[0].target,
                    points: pointsOf(ev),
                };
            } else {
                tap = undefined;
            }
        },
        {passive: true}
    );
    document.addEventListener(
        "touchmove",
        (ev) => {
            if (!tap) {
                return;
            }
            const now = pointsOf(ev);
            const moved = now.some((p, i) => {
                const s = tap?.points[i];
                return (
                    s != null && Math.hypot(p.x - s.x, p.y - s.y) > TAP_MOVE_PX
                );
            });
            if (moved) {
                tap = undefined;
            }
        },
        {passive: true}
    );
    document.addEventListener(
        "touchend",
        (ev) => {
            if (!tap || ev.touches.length > 0) {
                return;
            }
            const t = tap;
            tap = undefined;
            if (Date.now() - t.start > TAP_MS) {
                return;
            }
            const block = menuBlockAt(t.target);
            if (!block) {
                return;
            }
            ev.preventDefault();
            const x = (t.points[0].x + t.points[1].x) / 2;
            const y = (t.points[0].y + t.points[1].y) / 2;
            openBlockMenu(vctrl, clickAtPoint(x, y), block);
        },
        {passive: false}
    );
}

/**
 * Tells whether a block is at least partly in view.
 */
function inView(el: HTMLElement): boolean {
    const r = el.getBoundingClientRect();
    return r.bottom > 0 && r.top < window.innerHeight;
}

/**
 * Returns the block of an element, if it is in a block of the document.
 */
function blockOf(el: Element | null): ParContext | undefined {
    const par = el?.closest(".par");
    if (!par) {
        return undefined;
    }
    const ctx = tryCreateParContextOrHelp(par);
    return ctx instanceof ParContext ? ctx : undefined;
}

/**
 * Returns a click at a block, for the functions that place a menu at the
 * click.
 */
function clickAt(el: HTMLElement): MouseEvent {
    const r = el.getBoundingClientRect();
    return clickAtPoint(r.left + 20, r.top + 10);
}

/**
 * Returns a click at a point of the view.
 */
function clickAtPoint(x: number, y: number): MouseEvent {
    const e = new MouseEvent("click", {clientX: x, clientY: y});
    // A click made here has no page coordinates of its own.
    Object.defineProperty(e, "pageX", {value: x + window.scrollX});
    Object.defineProperty(e, "pageY", {value: y + window.scrollY});
    return e;
}

/**
 * Returns the block to move to from the focused one: the next or the
 * previous one; if the focused one is out of view, as after Page Down, the
 * first or last one in view, so that moving goes on from what is seen.
 */
function nextBlock(down: boolean): HTMLElement | undefined {
    const all = blocks();
    const current = document.activeElement?.closest<HTMLElement>(".par");
    const i = current ? all.indexOf(current) : -1;
    if (i < 0 || !inView(current!)) {
        const seen = all.filter(inView);
        return down ? seen[0] : seen[seen.length - 1];
    }
    return all[down ? i + 1 : i - 1];
}

/**
 * Moves the focus to a block and shows it.
 */
function focusBlock(el: HTMLElement) {
    const content = el.querySelector<HTMLElement>(":scope > .parContent");
    content?.focus({preventScroll: true});
    el.scrollIntoView({block: "nearest"});
}

/**
 * Handles the keys of blocks (see above).
 *
 * @returns True if the key was handled.
 */
export function handleBlockKey(vctrl: ViewCtrl, ev: KeyboardEvent): boolean {
    const active = document.activeElement;
    if (
        inField(active) ||
        inDialog(active) ||
        vctrl.editingHandler.getParEditor()
    ) {
        return false;
    }
    const editable = vctrl.item.rights.editable;
    const handler = vctrl.editingHandler;
    const selection = handler.selection;
    const ctrl = ev.ctrlKey || ev.metaKey;

    if (
        ev.altKey &&
        !ctrl &&
        (ev.key === "ArrowDown" || ev.key === "ArrowUp")
    ) {
        const target = nextBlock(ev.key === "ArrowDown");
        ev.preventDefault();
        if (!target) {
            return true;
        }
        const targetCtx = blockOf(target);
        if (editable && targetCtx && (selection || ev.shiftKey)) {
            if (selection) {
                handler.updateSelection(
                    targetCtx,
                    selection,
                    SelectionUpdateType.AllowShrink
                );
            } else {
                // Starts at the focused block, or at the one moved to.
                const start = blockOf(active) ?? targetCtx;
                vctrl.areaHandler.startSelection(clickAt(target), start);
                const started = handler.selection;
                if (started) {
                    handler.updateSelection(
                        targetCtx,
                        started,
                        SelectionUpdateType.AllowShrink
                    );
                }
            }
        }
        focusBlock(target);
        return true;
    }

    const block = blockOf(active);
    const opensMenu =
        ev.key === "ContextMenu" ||
        (ev.key === "F10" && ev.shiftKey && !ctrl && !ev.altKey);
    // On the page, outside the blocks, the first block in view.
    const menuBlock =
        block ??
        (onBlockOrPage(active)
            ? blockOf(blocks().find((b) => inView(b)) ?? null)
            : undefined);
    if (opensMenu && menuBlock) {
        ev.preventDefault();
        keyMenuOpenedAt = Date.now();
        if (!block) {
            focusBlock(menuBlock.par.htmlElement);
        }
        if (selection && editable && documentglobals().editMode == null) {
            // The functions of a selection are among those of the edit mode.
            watchEditMode("par");
        }
        void vctrl.closePopupIfOpen();
        vctrl.parmenuHandler.showOptionsWindow(
            clickAt(menuBlock.par.htmlElement),
            menuBlock
        );
        return true;
    }

    // Alt+N comments a block, which needs no right to edit.
    const altOnly = ev.altKey && !ctrl && !ev.shiftKey;
    if (
        altOnly &&
        ev.code === "KeyN" &&
        block &&
        onBlockOrPage(active) &&
        vctrl.item.rights.can_comment
    ) {
        ev.preventDefault();
        void vctrl.closePopupIfOpen();
        void vctrl.notesHandler.showNoteWindow(
            clickAt(block.par.htmlElement),
            block
        );
        return true;
    }

    // The other keys are those of copying, pasting and selecting, which an
    // element inside a block may use itself.
    if (!editable || !onBlockOrPage(active)) {
        return false;
    }
    const plain = !ev.shiftKey && !ev.altKey;
    const minSel = selection
        ? getMinimalUnbrokenSelection(selection.sel.start, selection.sel.end)
        : undefined;
    const textSelected = (window.getSelection()?.toString() ?? "") !== "";
    // Where a menu or a message of the key is placed.
    const at = () => {
        const el = block?.par.htmlElement ?? minSel?.start.par.htmlElement;
        return el ? clickAt(el) : new MouseEvent("click");
    };

    if (plain && ctrl && ev.code === "KeyE" && (selection ?? block)) {
        ev.preventDefault(); // Not to the address bar of Chrome.
        void vctrl.closePopupIfOpen();
        if (selection) {
            return handler.editCurrentSelection();
        }
        return block ? handler.editBlock(block) : false;
    }
    if (plain && ctrl && !textSelected) {
        if (ev.code === "KeyC" && minSel) {
            ev.preventDefault();
            vctrl.clipboardHandler.copySelection(at(), minSel);
            return true;
        }
        if (ev.code === "KeyX" && minSel) {
            ev.preventDefault();
            vctrl.clipboardHandler.cutSelection(at(), minSel);
            return true;
        }
        // Without a selection, the block that has the focus, or the area
        // that it starts or ends, as in the menu of the block.
        const area =
            block && !block.isDeletableOnItsOwn()
                ? handler.areaOfBlock(block)?.sel.sel
                : undefined;
        if (ev.code === "KeyC" && area) {
            ev.preventDefault();
            vctrl.clipboardHandler.copySelection(at(), area);
            return true;
        }
        if (ev.code === "KeyX" && area) {
            ev.preventDefault();
            vctrl.clipboardHandler.cutSelection(at(), area);
            return true;
        }
        if (ev.code === "KeyC" && block) {
            ev.preventDefault();
            void vctrl.clipboardHandler.copyPar(at(), block);
            return true;
        }
        if (ev.code === "KeyX" && block) {
            ev.preventDefault();
            void vctrl.clipboardHandler.cutPar(at(), block);
            return true;
        }
    }
    if (plain && ctrl && ev.code === "KeyV" && block) {
        ev.preventDefault();
        void vctrl.clipboardHandler.showPasteMenu(at(), block);
        return true;
    }
    if (plain && ctrl && ev.code === "KeyA" && selection) {
        // Only the blocks on the page: a part of a long document may not
        // be loaded.
        const all = blocks();
        const first = blockOf(all[0]);
        const last = blockOf(all[all.length - 1]);
        ev.preventDefault();
        if (first && last) {
            handler.setSelection(
                new UserSelection(new ParSelection(first, last), first)
            );
        }
        return true;
    }
    if (ev.altKey && !ctrl && ev.key === "Enter" && block && !selection) {
        ev.preventDefault();
        void vctrl.closePopupIfOpen();
        return handler.addBlock(block, ev.shiftKey);
    }
    if (ev.altKey && !ctrl && !ev.shiftKey && ev.code === "KeyA" && minSel) {
        ev.preventDefault();
        void vctrl.areaHandler.createArea(at(), minSel);
        return true;
    }
    if (
        ev.key === "Escape" &&
        !ctrl &&
        !ev.shiftKey &&
        !ev.altKey &&
        selection
    ) {
        void vctrl.closePopupIfOpen();
        vctrl.areaHandler.cancelSelection();
        return true;
    }
    return false;
}
