/**
 * Reads the conflict notes that a merge leaves inside a block; see
 * timApp/document/conflict_notes.py for their form.
 */

const START_NOTE = "{!conflict<";
const OTHER_NOTE = "{!conflict|";
const NOTE_END = "conflict!}";
// The number of lines is missing from notes of older versions.
const INFO_RE = /^\[both_changed\b(?:.*\blines=(\d+))?.*\]$/;

export interface IConflictVersions {
    // The text without the notes: the version that is in force.
    current: string;
    // The text with the other versions of the notes in place of the lines
    // they concern.
    other: string;
}

/**
 * Returns the two versions of a text with conflict notes.
 *
 * @param text Editor text.
 * @returns The versions, or undefined if the text has no complete note.
 */
export function conflictVersions(text: string): IConflictVersions | undefined {
    const lines = text.split("\n");
    const current: string[] = [];
    const other: string[] = [];
    // Index in current of the first line after a note before the lines.
    let keptStart: number | undefined;
    let found = false;
    for (let i = 0; i < lines.length; i++) {
        const line = lines[i];
        if (line.startsWith(START_NOTE) && line.trimEnd().endsWith(NOTE_END)) {
            keptStart = current.length;
            continue;
        }
        if (line.startsWith(OTHER_NOTE)) {
            const end = lines.findIndex(
                (l, j) => j > i && l.trimEnd() === NOTE_END
            );
            const info = end > i ? INFO_RE.exec(lines[end - 1]) : null;
            if (end < 0 || !info) {
                current.push(line);
                other.push(line);
                continue;
            }
            const count =
                keptStart !== undefined
                    ? current.length - keptStart
                    : Math.min(Number(info[1] ?? 0), current.length);
            other.splice(other.length - count, count);
            // The other version is followed by a help line and the info line.
            other.push(...lines.slice(i + 1, end - 2));
            keptStart = undefined;
            found = true;
            i = end;
            continue;
        }
        current.push(line);
        other.push(line);
    }
    return found
        ? {current: current.join("\n"), other: other.join("\n")}
        : undefined;
}
