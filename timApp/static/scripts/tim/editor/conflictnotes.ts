/**
 * Reads the conflict notes that a merge leaves inside a block; see
 * timApp/document/conflict_notes.py for their form.
 */

const START = "<<<<<<< [conflict]";
const END_RE = /^>>>>>>> \[conflict(?: [^\]]*)?\]/;
const SPLITTER = "=======";

export interface IConflictVersions {
    // The text without the notes: the version that is in force.
    current: string;
    // The text with the other versions of the notes instead.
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
    let found = false;
    for (let i = 0; i < lines.length; i++) {
        const line = lines[i];
        if (line.startsWith(START)) {
            let end = i + 1;
            while (
                end < lines.length &&
                !lines[end].startsWith(START) &&
                !END_RE.test(lines[end])
            ) {
                end++;
            }
            const inner = lines.slice(i + 1, end);
            const splitters = inner.filter((l) => l === SPLITTER).length;
            if (
                end < lines.length &&
                END_RE.test(lines[end]) &&
                splitters === 1
            ) {
                const splitter = inner.indexOf(SPLITTER);
                current.push(...inner.slice(0, splitter));
                other.push(...inner.slice(splitter + 1));
                found = true;
                i = end;
                continue;
            }
        }
        current.push(line);
        other.push(line);
    }
    return found
        ? {current: current.join("\n"), other: other.join("\n")}
        : undefined;
}
