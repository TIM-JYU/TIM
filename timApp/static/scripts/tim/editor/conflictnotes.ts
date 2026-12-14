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
