/**
 * Finding, replacing and ignoring a misspelled word of the preview in the
 * text of the editor, for the dialog of the spell check and for its menu
 * in the separate window of the preview.
 */

import type {ISpellWordInfo, PareditorController} from "tim/editor/pareditor";
import {vctrlInstance} from "tim/document/viewctrlinstance";

export enum SourceType {
    Comment,
    Paragraph,
    Other,
}

/**
 * Tells what kind of text the open editor has.
 */
export function spellSourceType(): SourceType {
    const vctrl = vctrlInstance!;
    if (vctrl.notesHandler.editor) {
        return SourceType.Comment;
    } else if (vctrl.editingHandler.getParEditor()) {
        return SourceType.Paragraph;
    }
    return SourceType.Other; // Can be e.g. timTable cell editor.
}

/**
 * Returns the index of the word in the editor text, or undefined if it is
 * not found.
 *
 * @param editorText The text of the editor.
 * @param info The word, its occurrence and the index of its block in the
 *     preview.
 * @param type The kind of the text.
 * @param range The part of the text that the preview shows, if it shows
 *     only a part: the block index counts the blocks of that part.
 */
export function computeSourcePosition(
    editorText: string,
    info: Readonly<ISpellWordInfo>,
    type: SourceType,
    range?: {start: number; end: number}
): number | undefined {
    const offset = range?.start ?? 0;
    if (range) {
        editorText = editorText.slice(range.start, range.end);
    }
    // If the word starts or ends with a non-ascii character, word boundary regex does not work.
    // See https://stackoverflow.com/questions/10590098/javascript-regexp-word-boundaries-unicode-characters
    const nonAsciiRe = /[åäöÅÄÖ]$|^[åäöÅÄÖ]/g;
    let word = info.word;
    const needsAsciiHack = nonAsciiRe.test(word);
    if (needsAsciiHack) {
        // We'll replace the non-ascii characters with uncommon ascii characters.
        const asciiChar = "X";
        const asciiRe = /[åäöÅÄÖ]/g;
        editorText = editorText.replace(asciiRe, asciiChar);
        word = word.replace(asciiRe, asciiChar);
    }

    let blocks =
        type == SourceType.Paragraph
            ? editorText.split(/(?:\n|^)(?:#-|(?:#+|`{3,}) *{.+})/)
            : [editorText];
    if (blocks[0].trim() == "") {
        blocks = blocks.slice(1);
    }
    const block = blocks[info.blockIndex];
    if (block == undefined) {
        return undefined;
    }
    const re = new RegExp(`\\b${word}\\b`, "g");
    let match;
    let index;
    let occurrence = 0;
    while ((match = re.exec(block)) != null) {
        occurrence++;
        if (occurrence == info.occurrence) {
            index = match.index;
            break;
        }
    }
    if (index == undefined) {
        return undefined;
    }
    return offset + index + editorText.indexOf(block);
}

/**
 * Selects the word in the editor.
 *
 * @returns False if the word was not found.
 */
export function selectSpellWord(
    pare: PareditorController,
    info: Readonly<ISpellWordInfo>,
    type: SourceType
): boolean {
    const editor = pare.getEditor()!;
    editor.focus();
    const pos = computeSourcePosition(
        editor.getEditorText(),
        info,
        type,
        pare.previewRange()
    );
    if (pos == undefined) {
        return false;
    }
    editor.setPosition([pos, pos + info.word.length]);
    return true;
}

/**
 * Replaces the word in the editor with a suggestion.
 *
 * @returns False if the word was not found.
 */
export function replaceSpellWord(
    pare: PareditorController,
    info: Readonly<ISpellWordInfo>,
    type: SourceType,
    replacement: string
): boolean {
    if (!selectSpellWord(pare, info, type)) {
        return false;
    }
    pare.getEditor()!.replaceSelectedText(replacement);
    return true;
}

/**
 * Marks the word in the editor not to be spell checked.
 *
 * @returns False if the word was not found.
 */
export function ignoreSpellWord(
    pare: PareditorController,
    info: Readonly<ISpellWordInfo>,
    type: SourceType
): boolean {
    if (!selectSpellWord(pare, info, type)) {
        return false;
    }
    pare.getEditor()!.surroundClicked("[", "]{.nospell}");
    return true;
}

/**
 * Tells whether a key is 0 without modifiers, which moves to the field
 * where the word can be written right.
 */
export function isOwnWordKey(ev: KeyboardEvent): boolean {
    return !ev.ctrlKey && !ev.metaKey && !ev.altKey && ev.key === "0";
}

/**
 * Returns the suggestion of a digit key 1-9, if there is one.
 */
export function suggestionOfKey(
    ev: KeyboardEvent,
    suggestions: readonly string[]
): string | undefined {
    if (ev.ctrlKey || ev.metaKey || ev.altKey || !/^[1-9]$/.test(ev.key)) {
        return undefined;
    }
    return suggestions[Number(ev.key) - 1];
}
