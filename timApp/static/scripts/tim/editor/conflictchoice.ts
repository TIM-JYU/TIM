/**
 * Choices between the versions of conflict notes, word by word.
 *
 * The lines of the two versions of a note are paired as in the line diff,
 * and a paired line is split into common parts and parts that differ. The
 * user picks for each differing part the current version, the other one,
 * both in the order picked, or neither. The result replaces the note.
 * Compared with the original text of the note, what only one side changed
 * is picked from that side to begin with, as a merge would take it.
 */

import type {IConflictNote} from "tim/editor/conflictnotes";
import {findConflictNotes} from "tim/editor/conflictnotes";
import {commonLines, lineChanges, TOKEN} from "tim/editor/linediff";

export type Side = "current" | "other";

export interface ISameSegment {
    kind: "same";
    text: string;
}

export interface IChoiceSegment {
    kind: "choice";
    current: string;
    other: string;
    // The versions picked, in order; empty for neither.
    picks: Side[];
}

export type Segment = ISameSegment | IChoiceSegment;

export interface IChoiceLine {
    segments: Segment[];
    // Whether the versions have this line; a line of one version only is
    // a single choice between it and nothing.
    hasCurrent: boolean;
    hasOther: boolean;
}

export interface IConflictChoice {
    note: IConflictNote;
    // Identifies the note across changes of the text.
    key: string;
    lines: IChoiceLine[];
    // Whether the user has picked something.
    dirty: boolean;
    // Whether the panel shows the lines; undefined for its default.
    open?: boolean;
}

/** Lines or tokens between stable ones, or one stable line or token. */
interface IDiff3Chunk {
    stable: boolean;
    base: string[];
    current: string[];
    other: string[];
}

/**
 * Compares two versions with their original: the items that all three
 * have are stable, and the items between them are compared as wholes.
 *
 * @param base The original.
 * @param current The current version.
 * @param other The other version.
 * @returns The chunks in order.
 */
function diff3(base: string[], current: string[], other: string[]) {
    const inCurrent = new Map(commonLines(base, current));
    const inOther = new Map(commonLines(base, other));
    const chunks: IDiff3Chunk[] = [];
    let b = 0;
    let c = 0;
    let o = 0;
    const addBetween = (bEnd: number, cEnd: number, oEnd: number) => {
        if (bEnd > b || cEnd > c || oEnd > o) {
            chunks.push({
                stable: false,
                base: base.slice(b, bEnd),
                current: current.slice(c, cEnd),
                other: other.slice(o, oEnd),
            });
        }
    };
    base.forEach((item, i) => {
        const ci = inCurrent.get(i);
        const oi = inOther.get(i);
        if (ci === undefined || oi === undefined) {
            return;
        }
        addBetween(i, ci, oi);
        chunks.push({
            stable: true,
            base: [item],
            current: [item],
            other: [item],
        });
        b = i + 1;
        c = ci + 1;
        o = oi + 1;
    });
    addBetween(base.length, current.length, other.length);
    return chunks;
}

function sameItems(a: string[], b: string[]) {
    return a.length === b.length && a.every((item, i) => item === b[i]);
}

/**
 * Returns which version to pick of a part that only one side changed from
 * the original, or undefined if both changed it.
 */
function changedSide(base: string, current: string, other: string) {
    if (current === base) {
        return "other";
    }
    return other === base ? "current" : undefined;
}

/** Adds text to the parts, joined to a common part before it. */
function addSame(segments: Segment[], text: string) {
    const last = segments[segments.length - 1];
    if (last?.kind === "same") {
        last.text += text;
    } else if (text !== "") {
        segments.push({kind: "same", text});
    }
}

/**
 * Splits two versions of a line into common and differing parts. With the
 * original line, a part that only one side changed is picked from it.
 */
function lineSegments(current: string, other: string, base?: string) {
    const segments: Segment[] = [];
    const tokens = (line: string) => line.match(TOKEN) ?? [];
    // Without the original, the current version stands for it, so that
    // the parts common to the versions are found.
    const original = tokens(base ?? current);
    for (const chunk of diff3(original, tokens(current), tokens(other))) {
        const [b, c, o] = [chunk.base, chunk.current, chunk.other].map((t) =>
            t.join("")
        );
        if (chunk.stable || c === o) {
            addSame(segments, c);
            continue;
        }
        const side = base === undefined ? undefined : changedSide(b, c, o);
        segments.push({
            kind: "choice",
            current: c,
            other: o,
            picks: [side ?? "current"],
        });
    }
    return segments;
}

/**
 * Pairs the lines of two versions as in the line diff.
 *
 * @param current Lines of the current version.
 * @param other Lines of the other version.
 * @param base Lines of the original at the same place, used for the line
 *     at the same position, or undefined.
 */
function pairedLines(current: string[], other: string[], base?: string[]) {
    const lines: IChoiceLine[] = [];
    let index = 0;
    for (const change of lineChanges(current, other)) {
        if ("same" in change) {
            lines.push({
                segments: [{kind: "same", text: change.same}],
                hasCurrent: true,
                hasOther: true,
            });
            index++;
            continue;
        }
        const {removed, added} = change;
        for (let k = 0; k < Math.max(removed.length, added.length); k++) {
            const hasCurrent = k < removed.length;
            const hasOther = k < added.length;
            lines.push({
                segments:
                    hasCurrent && hasOther
                        ? lineSegments(removed[k], added[k], base?.[index + k])
                        : [
                              {
                                  kind: "choice",
                                  current: hasCurrent ? removed[k] : "",
                                  other: hasOther ? added[k] : "",
                                  picks: ["current"],
                              },
                          ],
                hasCurrent,
                hasOther,
            });
        }
        index += removed.length;
    }
    return lines;
}

/**
 * Builds the choices of a note. A line or a part of a line that only one
 * side changed from the original is picked from that side; the rest is
 * picked from the current version.
 */
function buildChoice(note: IConflictNote, key: string): IConflictChoice {
    const lines: IChoiceLine[] = [];
    for (const chunk of diff3(note.base, note.current, note.other)) {
        const {base, current, other} = chunk;
        if (chunk.stable || sameItems(current, other)) {
            lines.push(...pairedLines(current, current));
            continue;
        }
        const side = sameItems(current, base)
            ? "other"
            : sameItems(other, base)
            ? "current"
            : undefined;
        if (side) {
            const changed = pairedLines(current, other);
            changed.forEach((line) => pickLine(line, side));
            lines.push(...changed);
        } else {
            lines.push(...pairedLines(current, other, base));
        }
    }
    return {note, key, lines, dirty: false};
}

/**
 * Finds the conflict notes of a text and their choices. Choices of notes
 * that are also in previous keep what the user picked.
 *
 * @param text Editor text.
 * @param previous Choices of an earlier version of the text.
 * @returns The choices of the notes of text.
 */
export function conflictChoices(
    text: string,
    previous: IConflictChoice[] = []
): IConflictChoice[] {
    const kept = new Map(previous.map((c) => [c.key, c]));
    const seen = new Map<string, number>();
    return findConflictNotes(text.split("\n")).map((note) => {
        const content = JSON.stringify([note.current, note.base, note.other]);
        const count = seen.get(content) ?? 0;
        seen.set(content, count + 1);
        const key = `${count}:${content}`;
        const old = kept.get(key);
        return old ? {...old, note} : buildChoice(note, key);
    });
}

/** Joins picked texts, with a space between words that would touch. */
function joinPicks(texts: string[]): string {
    let result = "";
    for (const text of texts) {
        if (result && text && !/\s$/.test(result) && !/^\s/.test(text)) {
            result += " ";
        }
        result += text;
    }
    return result;
}

/** Returns the text of a segment as picked. */
export function segmentText(segment: Segment): string {
    if (segment.kind === "same") {
        return segment.text;
    }
    return joinPicks(segment.picks.map((side) => segment[side]));
}

/**
 * Returns the result of a line, or undefined if the line is left out:
 * nothing was picked of a line that had text.
 */
export function lineResult(line: IChoiceLine): string | undefined {
    const text = line.segments.map(segmentText).join("");
    const hadText = line.segments.some(
        (s) => s.kind === "choice" && (s.current !== "" || s.other !== "")
    );
    return text === "" && hadText ? undefined : text;
}

/**
 * Picks a version of a part.
 *
 * @param segment The part.
 * @param side The version.
 * @param add Whether to add it after the versions already picked, or to
 *     take it away if it is picked; otherwise only it is picked, or nothing
 *     if only it was picked.
 */
export function pickSegment(segment: IChoiceSegment, side: Side, add: boolean) {
    const at = segment.picks.indexOf(side);
    if (add) {
        if (at < 0) {
            segment.picks.push(side);
        } else {
            segment.picks.splice(at, 1);
        }
    } else {
        segment.picks = segment.picks.length === 1 && at === 0 ? [] : [side];
    }
}

/** Picks one version of every part of a line. */
export function pickLine(line: IChoiceLine, side: Side) {
    for (const segment of line.segments) {
        if (segment.kind === "choice") {
            segment.picks = [side];
        }
    }
}

/**
 * Tells which version the parts of a note are picked from: one side if
 * every part is picked from it alone, otherwise "mixed".
 */
export function pickedSide(choice: IConflictChoice): Side | "mixed" {
    const sides = new Set<string>();
    for (const line of choice.lines) {
        for (const segment of line.segments) {
            if (segment.kind === "choice") {
                sides.add(segment.picks.join(","));
            }
        }
    }
    const [only] = sides;
    return sides.size === 1 && (only === "current" || only === "other")
        ? only
        : sides.size === 0
        ? "current"
        : "mixed";
}

/**
 * Replaces the notes that the user has picked something of with the result.
 *
 * @param text Editor text that the choices were made of.
 * @param choices The choices of its notes.
 * @returns The new text.
 */
export function applyChoices(text: string, choices: IConflictChoice[]): string {
    const lines = text.split("\n");
    for (const choice of [...choices].reverse()) {
        if (!choice.dirty) {
            continue;
        }
        const result = choice.lines
            .map(lineResult)
            .filter((line): line is string => line !== undefined);
        lines.splice(
            choice.note.start,
            choice.note.end - choice.note.start + 1,
            ...result
        );
    }
    return lines.join("\n");
}
