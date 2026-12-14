/**
 * Reads the conflict notes that a merge leaves inside a block; see
 * timApp/document/conflict_notes.py for their form.
 */

const START = "<<<<<<< [conflict]";
const BASE = "||||||| [conflict]";
const END_RE = /^>>>>>>> \[conflict(?: [^\]]*)?\]/;
const SPLITTER = "=======";

export interface IConflictNote {
    // Indexes of the start and end lines of the note in the text.
    start: number;
    end: number;
    // The version in force, the common base (empty if the note has no base
    // part) and the other version.
    current: string[];
    base: string[];
    other: string[];
}

export interface IConflictVersions {
    // The text without the notes: the version that is in force.
    current: string;
    // The text with the other versions of the notes instead.
    other: string;
}

/**
 * Finds the complete conflict notes of a text.
 *
 * @param lines Lines of the text.
 * @returns The notes in the order of the text.
 */
export function findConflictNotes(lines: string[]): IConflictNote[] {
    const notes: IConflictNote[] = [];
    for (let i = 0; i < lines.length; i++) {
        if (!lines[i].startsWith(START)) {
            continue;
        }
        let end = i + 1;
        while (
            end < lines.length &&
            !lines[end].startsWith(START) &&
            !END_RE.test(lines[end])
        ) {
            end++;
        }
        if (end >= lines.length || !END_RE.test(lines[end])) {
            continue;
        }
        const inner = lines.slice(i + 1, end);
        const splitters = inner.filter((l) => l === SPLITTER).length;
        const bases = inner.filter((l) => l.startsWith(BASE)).length;
        const splitter = inner.indexOf(SPLITTER);
        const base = inner.findIndex((l) => l.startsWith(BASE));
        if (splitters !== 1 || bases > 1 || base > splitter) {
            continue;
        }
        notes.push({
            start: i,
            end: end,
            current: inner.slice(0, base < 0 ? splitter : base),
            base: base < 0 ? [] : inner.slice(base + 1, splitter),
            other: inner.slice(splitter + 1),
        });
        i = end;
    }
    return notes;
}

/**
 * Returns the two versions of a text with conflict notes.
 *
 * @param text Editor text.
 * @returns The versions, or undefined if the text has no complete note.
 */
export function conflictVersions(text: string): IConflictVersions | undefined {
    const lines = text.split("\n");
    const notes = findConflictNotes(lines);
    if (notes.length === 0) {
        return undefined;
    }
    const current: string[] = [];
    const other: string[] = [];
    let previous = 0;
    for (const note of notes) {
        current.push(...lines.slice(previous, note.start), ...note.current);
        other.push(...lines.slice(previous, note.start), ...note.other);
        previous = note.end + 1;
    }
    current.push(...lines.slice(previous));
    other.push(...lines.slice(previous));
    return {current: current.join("\n"), other: other.join("\n")};
}

export interface INoteContext {
    // Lines of the text just before and after the note, not of other notes.
    before: string[];
    after: string[];
    // The nearest Markdown heading before the note, if any.
    heading?: string;
}

const HEADING_RE = /^#{1,6}\s+\S/;
const FENCE_RE = /^\s*(```|~~~)/;

/**
 * Finds where the notes are in the text, so that a note can be told apart
 * in a long text: the lines around it and the heading before it. Of a
 * note, only its current version counts for the heading.
 *
 * @param lines Lines of the text.
 * @param notes Notes of the text, in order.
 * @param around How many lines to take before and after a note.
 * @returns The context of each note.
 */
export function noteContexts(
    lines: string[],
    notes: IConflictNote[],
    around = 2
): INoteContext[] {
    const headings: Array<string | undefined> = [];
    let heading: string | undefined;
    let inFence = false;
    let k = 0;
    for (let i = 0; i < lines.length && k < notes.length; i++) {
        const note = notes[k];
        if (i === note.start) {
            headings.push(heading);
        }
        const inNote = i >= note.start && i <= note.end;
        const inCurrent =
            i > note.start && i <= note.start + note.current.length;
        if (i === note.end) {
            k++;
        }
        if (inNote && !inCurrent) {
            continue;
        }
        if (FENCE_RE.test(lines[i])) {
            inFence = !inFence;
        } else if (!inFence && HEADING_RE.test(lines[i])) {
            heading = lines[i].trim();
        }
    }
    return notes.map((note, n) => {
        const from = Math.max(
            note.start - around,
            n > 0 ? notes[n - 1].end + 1 : 0
        );
        const to = Math.min(
            note.end + 1 + around,
            n + 1 < notes.length ? notes[n + 1].start : lines.length
        );
        return {
            before: lines.slice(from, note.start),
            after: lines.slice(note.end + 1, to),
            heading: headings[n],
        };
    });
}

/**
 * Returns the character offsets of whole lines of a text.
 *
 * @param text The text.
 * @param start Index of the first line.
 * @param end Index of the last line.
 * @returns The offset of the start of the first line and of the end of the
 *     last one.
 */
export function lineOffsets(
    text: string,
    start: number,
    end: number
): [number, number] {
    const lines = text.split("\n");
    let offset = 0;
    for (let i = 0; i < start; i++) {
        offset += lines[i].length + 1;
    }
    let endOffset = offset;
    for (let i = start; i <= end && i < lines.length; i++) {
        endOffset += lines[i].length + 1;
    }
    return [offset, Math.max(offset, endOffset - 1)];
}
