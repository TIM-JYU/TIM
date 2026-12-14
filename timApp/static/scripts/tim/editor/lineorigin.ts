/**
 * Tells for each line of a text about to be saved after a merge whose
 * change it is: the user's, someone else's, or made after the merge. The
 * lines that the text no longer has are included, marked removed.
 */
import type {IDiffPart} from "tim/editor/linediff";
import {lineChanges, pairParts} from "tim/editor/linediff";

// Whose change a line is. "same" lines were in the loaded text or came
// from both.
export type LineOrigin = "same" | "mine" | "theirs" | "edited";

export interface IOriginLine {
    origin: LineOrigin;
    // Whether the change removes the line.
    removed: boolean;
    text: string;
    // For a line paired with the one that it replaces, its parts with the
    // changed ones marked.
    parts?: IDiffPart[];
}

export interface IOriginGap {
    // The number of unchanged lines left out.
    skipped: number;
}

export interface IMergeTexts {
    // The text that the user saved.
    mine: string;
    // The text as others saved it meanwhile.
    theirs: string;
    // The text as the editor loaded it.
    base?: string;
}

/**
 * Leaves out the block IDs and the conflict class of a block line, which
 * the server adds and which say nothing about the content.
 */
export function withoutBlockIds(line: string): string {
    const m = /^(#.*?)\s*\{([^{}]*)\}\s*$/.exec(line);
    if (!m) {
        return line;
    }
    const attrs = m[2]
        .replace(/\bid="[^"]*"/g, "")
        .replace(/(^|\s)\.tim-conflict(?=\s|$)/g, " ")
        .trim();
    return attrs ? `${m[1]} {${attrs}}` : m[1];
}

function textLines(text: string) {
    const lines = text.replace(/\n+$/, "").split("\n").map(withoutBlockIds);
    // A first block line without attributes, left by the conflict class,
    // is the same as none.
    return lines[0] === "#-" ? lines.slice(1) : lines;
}

/** For each line of a, the index of the same line in b, if b has it. */
function matches(a: string[], b: string[]): Array<number | undefined> {
    const result = new Array<number | undefined>(a.length).fill(undefined);
    let i = 0;
    let j = 0;
    for (const change of lineChanges(a, b)) {
        if ("same" in change) {
            result[i++] = j++;
        } else {
            i += change.removed.length;
            j += change.added.length;
        }
    }
    return result;
}

/**
 * Returns for each line of a the index of the result line after the last
 * common line before it, so that a removed line is shown where it was,
 * before the lines that replace it.
 */
function positions(toResult: Array<number | undefined>) {
    const result = new Array<number>(toResult.length);
    let next = 0;
    toResult.forEach((j, i) => {
        result[i] = next;
        if (j !== undefined) {
            next = j + 1;
        }
    });
    return result;
}

/**
 * Tells whose change each line of a text is, and which lines it removed.
 *
 * @param result The text about to be saved.
 * @param texts The texts that the merge was made of.
 * @returns The lines of the result, and the removed lines where they were.
 */
export function lineOrigins(result: string, texts: IMergeTexts): IOriginLine[] {
    const r = textLines(result);
    const m = textLines(texts.mine);
    const t = textLines(texts.theirs);
    const b = texts.base !== undefined ? textLines(texts.base) : undefined;
    const rm = matches(r, m);
    const rt = matches(r, t);
    const lines: IOriginLine[] = r.map((text, i) => {
        const inMine = rm[i] !== undefined;
        const inTheirs = rt[i] !== undefined;
        const origin: LineOrigin =
            inMine && inTheirs
                ? "same"
                : inMine
                ? "mine"
                : inTheirs
                ? "theirs"
                : "edited";
        return {origin, removed: false, text};
    });
    // Removed lines by the index of the result line that they come before.
    const removed = new Map<number, IOriginLine[]>();
    const add = (at: number, origin: LineOrigin, text: string) => {
        const list = removed.get(at) ?? [];
        list.push({origin, removed: true, text});
        removed.set(at, list);
    };
    const mr = matches(m, r);
    const tr = matches(t, r);
    const mPos = positions(mr);
    const tPos = positions(tr);
    if (b) {
        // A line of the loaded text is removed by whoever no longer has it.
        const br = matches(b, r);
        const bm = matches(b, m);
        const bt = matches(b, t);
        const bPos = positions(br);
        b.forEach((text, i) => {
            if (br[i] !== undefined) {
                return;
            }
            const inMine = bm[i] !== undefined;
            const inTheirs = bt[i] !== undefined;
            add(
                bPos[i],
                inMine && !inTheirs
                    ? "theirs"
                    : inMine && inTheirs
                    ? "edited"
                    : "mine",
                text
            );
        });
        // A line that one side added and the result has not was left out
        // after the merge, by picking the other version or by editing.
        const inBase = new Set(
            matches(m, b).flatMap((j, i) => (j !== undefined ? [i] : []))
        );
        const theirsInBase = new Set(
            matches(t, b).flatMap((j, i) => (j !== undefined ? [i] : []))
        );
        m.forEach((text, i) => {
            if (mr[i] === undefined && !inBase.has(i)) {
                add(mPos[i], "edited", text);
            }
        });
        const theirsInMine = new Set(
            matches(m, t).flatMap((j) => (j !== undefined ? [j] : []))
        );
        t.forEach((text, i) => {
            if (
                tr[i] === undefined &&
                !theirsInBase.has(i) &&
                !theirsInMine.has(i)
            ) {
                add(tPos[i], "edited", text);
            }
        });
    } else {
        // Without the loaded text, a line that the user saved and the
        // result has not was removed by others.
        m.forEach((text, i) => {
            if (mr[i] === undefined) {
                add(mPos[i], "theirs", text);
            }
        });
    }
    const all: IOriginLine[] = [];
    for (let i = 0; i <= lines.length; i++) {
        all.push(...(removed.get(i) ?? []));
        if (i < lines.length) {
            all.push(lines[i]);
        }
    }
    return all;
}

/**
 * Pairs removed lines with the lines that replace them, the first removed
 * with the first added and so on, and marks their changed parts.
 *
 * @param lines The lines with their origins, removed lines first at each
 * place; their parts are set.
 */
export function markChangedParts(lines: IOriginLine[]) {
    const added = (l: IOriginLine) => !l.removed && l.origin !== "same";
    let i = 0;
    while (i < lines.length) {
        let k = i;
        while (k < lines.length && lines[k].removed) {
            k++;
        }
        let m = k;
        while (m < lines.length && added(lines[m])) {
            m++;
        }
        for (let n = 0; n < Math.min(k - i, m - k); n++) {
            const [before, after] = pairParts(
                lines[i + n].text,
                lines[k + n].text
            );
            lines[i + n].parts = before;
            lines[k + n].parts = after;
        }
        i = Math.max(m, i + 1);
    }
}

/**
 * Leaves out long runs of unchanged lines, so that the changes of a long
 * text are seen. The lines next to a change are kept.
 *
 * @param lines The lines with their origins.
 * @param context The number of unchanged lines kept next to a change.
 * @returns The lines, and gaps in place of the lines left out.
 */
export function withoutUnchanged(
    lines: IOriginLine[],
    context = 2
): Array<IOriginLine | IOriginGap> {
    const changed = (l: IOriginLine) => l.removed || l.origin !== "same";
    const near = lines.map(() => false);
    lines.forEach((line, i) => {
        if (changed(line)) {
            for (
                let k = Math.max(0, i - context);
                k <= Math.min(lines.length - 1, i + context);
                k++
            ) {
                near[k] = true;
            }
        }
    });
    const result: Array<IOriginLine | IOriginGap> = [];
    let skipped = 0;
    lines.forEach((line, i) => {
        if (near[i]) {
            if (skipped > 0) {
                result.push({skipped});
                skipped = 0;
            }
            result.push(line);
        } else {
            skipped++;
        }
    });
    if (skipped > 0) {
        result.push({skipped});
    }
    return result;
}
