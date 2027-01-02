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

/** A part of a changed text: common, removed or added. */
export interface IInlinePart {
    text: string;
    kind: "same" | "del" | "ins";
}

/** Adds a part, joined to the last one if it is of the same kind. */
function pushInline(
    parts: IInlinePart[],
    text: string,
    kind: IInlinePart["kind"]
) {
    const last = parts[parts.length - 1];
    if (last?.kind === kind) {
        last.text += text;
    } else if (text !== "") {
        parts.push({text, kind});
    }
}

/**
 * Goes through two lists in order: the removed and added items between
 * common ones, and the common ones.
 */
function walk(
    a: string[],
    b: string[],
    gap: (removed: string[], added: string[]) => void,
    same: (item: string) => void
) {
    let i = 0;
    let j = 0;
    for (const [ci, cj] of [...commonLines(a, b), [a.length, b.length]]) {
        gap(a.slice(i, ci), b.slice(j, cj));
        if (ci < a.length) {
            same(a[ci]);
        }
        i = ci + 1;
        j = cj + 1;
    }
}

/** The parts of one of the texts: without the other one's parts. */
function side(parts: IInlinePart[], other: IInlinePart["kind"]) {
    const result: IInlinePart[] = [];
    for (const p of parts) {
        if (p.kind !== other) {
            pushInline(result, p.text, p.kind);
        }
    }
    return result;
}

/**
 * Marks the changed characters of a word replaced by another, if they are
 * one run in each word and fewer than the unchanged ones.
 *
 * @returns The parts of both words in order, or undefined if the words are
 * to be marked whole.
 */
function letterParts(a: string, b: string): IInlinePart[] | undefined {
    const ca = [...a];
    const cb = [...b];
    if (ca.length * cb.length > MAX_LETTER_CELLS) {
        return undefined;
    }
    const parts: IInlinePart[] = [];
    walk(
        ca,
        cb,
        (removed, added) => {
            pushInline(parts, removed.join(""), "del");
            pushInline(parts, added.join(""), "ins");
        },
        (c) => pushInline(parts, c, "same")
    );
    const runs = (kind: IInlinePart["kind"], other: IInlinePart["kind"]) =>
        side(parts, other).filter((p) => p.kind === kind).length;
    if (
        2 * sameLength(parts) < Math.max(ca.length, cb.length) ||
        runs("del", "ins") > MAX_MARKED_RUNS ||
        runs("ins", "del") > MAX_MARKED_RUNS
    ) {
        return undefined;
    }
    return parts;
}

function sameLength(parts: IInlinePart[]) {
    return parts
        .filter((p) => p.kind === "same")
        .reduce((n, p) => n + [...p.text].length, 0);
}

/**
 * Compares a changed text with the text it replaces by words. A word
 * replaced by one word has only its changed characters marked, if they
 * are one run.
 *
 * @param a The text before.
 * @param b The text after.
 * @returns The common, removed and added parts in order, the removed ones
 * before the added ones that replace them.
 */
export function inlineParts(a: string, b: string): IInlinePart[] {
    const parts: IInlinePart[] = [];
    walk(
        a.match(TOKEN) ?? [],
        b.match(TOKEN) ?? [],
        (removed, added) => {
            const letters =
                removed.length === 1 &&
                added.length === 1 &&
                WORD.test(removed[0]) &&
                WORD.test(added[0])
                    ? letterParts(removed[0], added[0])
                    : undefined;
            if (letters) {
                letters.forEach((p) => pushInline(parts, p.text, p.kind));
            } else {
                pushInline(parts, removed.join(""), "del");
                pushInline(parts, added.join(""), "ins");
            }
        },
        (token) => pushInline(parts, token, "same")
    );
    return parts;
}

/**
 * Returns whether two lines are alike enough to show one as a change of
 * the other: more than half of the longer one is common.
 */
export function similarLines(a: string, b: string) {
    const length = Math.max([...a].length, [...b].length);
    return length > 0 && 2 * sameLength(inlineParts(a, b)) > length;
}

/**
 * Splits a changed text and the text it replaces into common parts and
 * parts that differ, as inlineParts.
 *
 * @param a The text before.
 * @param b The text after.
 * @returns The parts of a and of b, adjacent parts of the same kind joined.
 */
export function pairParts(a: string, b: string): [IDiffPart[], IDiffPart[]] {
    const parts = inlineParts(a, b);
    const toDiff = (kind: IInlinePart["kind"], other: IInlinePart["kind"]) =>
        side(parts, other).map((p) => ({
            text: p.text,
            changed: p.kind === kind,
        }));
    return [toDiff("del", "ins"), toDiff("ins", "del")];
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
