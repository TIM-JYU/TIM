/**
 * A line diff of two texts for showing what a merge changed, with the
 * changed characters of a changed line marked.
 */

export interface IDiffPart {
    text: string;
    // Whether these characters differ from the paired line.
    changed: boolean;
}

export interface IDiffLine {
    kind: "same" | "del" | "ins";
    parts: IDiffPart[];
}

// Above this many line pairs the lines between the common start and end
// are shown as removed and added, without looking for common lines.
const MAX_LCS_CELLS = 4_000_000;

/**
 * Returns the common items of a and b by longest common subsequence.
 *
 * @param a Lines or words.
 * @param b Lines or words.
 * @returns For each common item, its index in a and in b.
 */
export function commonLines(a: string[], b: string[]): Array<[number, number]> {
    if (a.length * b.length > MAX_LCS_CELLS) {
        return [];
    }
    const n = a.length;
    const m = b.length;
    // lengths[i][j]: length of the LCS of a[i:] and b[j:].
    const lengths = Array.from({length: n + 1}, () =>
        new Array<number>(m + 1).fill(0)
    );
    for (let i = n - 1; i >= 0; i--) {
        for (let j = m - 1; j >= 0; j--) {
            lengths[i][j] =
                a[i] === b[j]
                    ? lengths[i + 1][j + 1] + 1
                    : Math.max(lengths[i + 1][j], lengths[i][j + 1]);
        }
    }
    const result: Array<[number, number]> = [];
    let i = 0;
    let j = 0;
    while (i < n && j < m) {
        if (a[i] === b[j]) {
            result.push([i, j]);
            i++;
            j++;
        } else if (lengths[i + 1][j] >= lengths[i][j + 1]) {
            i++;
        } else {
            j++;
        }
    }
    return result;
}

// Words, runs of white space and single other characters, so that the
// changed words of a changed line are marked, not whole runs between them.
export const TOKEN = /[\p{L}\p{N}_]+|\s+|./gu;

/**
 * Splits a changed line into parts that are common with the line it
 * replaces and parts that differ from it, by comparing words.
 *
 * @param line The line to split.
 * @param other The paired line.
 * @returns The parts of line, adjacent parts of the same kind joined.
 */
function lineParts(line: string, other: string): IDiffPart[] {
    const tokens = line.match(TOKEN) ?? [];
    const common = new Set(
        commonLines(tokens, other.match(TOKEN) ?? []).map(([i]) => i)
    );
    const parts: IDiffPart[] = [];
    tokens.forEach((text, i) => {
        const changed = !common.has(i);
        const last = parts[parts.length - 1];
        if (last?.changed === changed) {
            last.text += text;
        } else {
            parts.push({text, changed});
        }
    });
    return parts;
}

/**
 * Adds the removed and added lines between two common lines. A removed
 * line and the added line at the same place in the run are paired, so
 * that their changed characters are marked.
 */
function addChange(result: IDiffLine[], removed: string[], added: string[]) {
    const paired = (lines: string[], others: string[], i: number) =>
        i < others.length
            ? lineParts(lines[i], others[i])
            : [{text: lines[i], changed: false}];
    removed.forEach((_, i) =>
        result.push({kind: "del", parts: paired(removed, added, i)})
    );
    added.forEach((_, i) =>
        result.push({kind: "ins", parts: paired(added, removed, i)})
    );
}

/** A common line, or the lines removed and added between common lines. */
export type LineChange = {same: string} | {removed: string[]; added: string[]};

/**
 * Compares two lists of lines.
 *
 * @param a Lines before.
 * @param b Lines after.
 * @returns The common lines and the changes between them, in order.
 */
export function lineChanges(a: string[], b: string[]): LineChange[] {
    // The common start and end are found directly, so that the LCS of a
    // long text with a few changes stays small.
    let start = 0;
    while (start < a.length && start < b.length && a[start] === b[start]) {
        start++;
    }
    let end = 0;
    while (
        end < a.length - start &&
        end < b.length - start &&
        a[a.length - 1 - end] === b[b.length - 1 - end]
    ) {
        end++;
    }
    const middle = commonLines(
        a.slice(start, a.length - end),
        b.slice(start, b.length - end)
    ).map(([ci, cj]): [number, number] => [ci + start, cj + start]);
    const common: Array<[number, number]> = [
        ...Array.from({length: start}, (_, k): [number, number] => [k, k]),
        ...middle,
        ...Array.from({length: end}, (_, k): [number, number] => [
            a.length - end + k,
            b.length - end + k,
        ]),
    ];
    const result: LineChange[] = [];
    let i = 0;
    let j = 0;
    for (const [ci, cj] of [...common, [a.length, b.length]]) {
        const removed = a.slice(i, ci);
        const added = b.slice(j, cj);
        if (removed.length > 0 || added.length > 0) {
            result.push({removed, added});
        }
        if (ci < a.length) {
            result.push({same: a[ci]});
        }
        i = ci + 1;
        j = cj + 1;
    }
    return result;
}

/**
 * Compares two texts line by line.
 *
 * @param oldText Text before.
 * @param newText Text after.
 * @returns The lines of both texts: common lines once, removed lines
 * before the added lines that replace them.
 */
export function diffLines(oldText: string, newText: string): IDiffLine[] {
    // Empty lines at the end, such as the editor's last newline, are not
    // a difference worth showing.
    const a = oldText.replace(/\n+$/, "").split("\n");
    const b = newText.replace(/\n+$/, "").split("\n");
    const result: IDiffLine[] = [];
    for (const change of lineChanges(a, b)) {
        if ("same" in change) {
            result.push({
                kind: "same",
                parts: [{text: change.same, changed: false}],
            });
        } else {
            addChange(result, change.removed, change.added);
        }
    }
    return result;
}
