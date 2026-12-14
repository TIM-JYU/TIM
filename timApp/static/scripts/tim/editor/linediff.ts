/**
 * Line and word comparisons for showing what a merge changed, with the
 * changed characters of a changed line marked.
 */

export interface IDiffPart {
    text: string;
    // Whether these characters differ from the paired line.
    changed: boolean;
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

// A word that changed in more runs of characters than this is marked
// whole, as is one whose changed characters are more than its unchanged
// ones: a single run is easy to see, more of them are not.
const MAX_MARKED_RUNS = 1;
// Above this many character pairs a changed word is marked whole.
const MAX_LETTER_CELLS = 10_000;

const WORD = /^[\p{L}\p{N}_]+$/u;

/** Adds a part, joined to the last one if it is of the same kind. */
function pushPart(parts: IDiffPart[], text: string, changed: boolean) {
    const last = parts[parts.length - 1];
    if (last?.changed === changed) {
        last.text += text;
    } else if (text !== "") {
        parts.push({text, changed});
    }
}

/**
 * Marks the changed characters of a word replaced by another, if they are
 * one run in each word and fewer than the unchanged ones.
 *
 * @returns The parts of both words, or undefined if the words are to be
 * marked whole.
 */
function letterParts(
    a: string,
    b: string
): [IDiffPart[], IDiffPart[]] | undefined {
    const ca = [...a];
    const cb = [...b];
    if (ca.length * cb.length > MAX_LETTER_CELLS) {
        return undefined;
    }
    const common = commonLines(ca, cb);
    if (2 * common.length < Math.max(ca.length, cb.length)) {
        return undefined;
    }
    const sideParts = (chars: string[], kept: Set<number>) => {
        const parts: IDiffPart[] = [];
        chars.forEach((c, i) => pushPart(parts, c, !kept.has(i)));
        return parts;
    };
    const pa = sideParts(ca, new Set(common.map(([i]) => i)));
    const pb = sideParts(cb, new Set(common.map(([, j]) => j)));
    const runs = (parts: IDiffPart[]) => parts.filter((p) => p.changed).length;
    if (runs(pa) > MAX_MARKED_RUNS || runs(pb) > MAX_MARKED_RUNS) {
        return undefined;
    }
    return [pa, pb];
}

/**
 * Splits a changed text and the text it replaces into common parts and
 * parts that differ, by comparing words. A word replaced by one word has
 * only its changed characters marked, if they are one run.
 *
 * @param a The text before.
 * @param b The text after.
 * @returns The parts of a and of b, adjacent parts of the same kind joined.
 */
export function pairParts(a: string, b: string): [IDiffPart[], IDiffPart[]] {
    const ta = a.match(TOKEN) ?? [];
    const tb = b.match(TOKEN) ?? [];
    const pa: IDiffPart[] = [];
    const pb: IDiffPart[] = [];
    let i = 0;
    let j = 0;
    for (const [ci, cj] of [...commonLines(ta, tb), [ta.length, tb.length]]) {
        const removed = ta.slice(i, ci);
        const added = tb.slice(j, cj);
        const letters =
            removed.length === 1 &&
            added.length === 1 &&
            WORD.test(removed[0]) &&
            WORD.test(added[0])
                ? letterParts(removed[0], added[0])
                : undefined;
        if (letters) {
            letters[0].forEach((p) => pushPart(pa, p.text, p.changed));
            letters[1].forEach((p) => pushPart(pb, p.text, p.changed));
        } else {
            removed.forEach((text) => pushPart(pa, text, true));
            added.forEach((text) => pushPart(pb, text, true));
        }
        if (ci < ta.length) {
            pushPart(pa, ta[ci], false);
            pushPart(pb, tb[cj], false);
        }
        i = ci + 1;
        j = cj + 1;
    }
    return [pa, pb];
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
