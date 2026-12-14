/**
 * Choices between the versions of conflict notes, word by word.
 *
 * The lines of the two versions of a note are paired as in the line diff,
 * and a paired line is split into common parts and parts that differ. The
 * user picks for each differing part the current version, the other one,
 * both in the order picked, or neither. The result replaces the note.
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
}

/** Splits two versions of a line into common and differing parts. */
function lineSegments(current: string, other: string): Segment[] {
    const a = current.match(TOKEN) ?? [];
    const b = other.match(TOKEN) ?? [];
    const segments: Segment[] = [];
    const addSame = (text: string) => {
        const last = segments[segments.length - 1];
        if (last?.kind === "same") {
            last.text += text;
        } else {
            segments.push({kind: "same", text});
        }
    };
    let i = 0;
    let j = 0;
    for (const [ci, cj] of [...commonLines(a, b), [a.length, b.length]]) {
        const removed = a.slice(i, ci).join("");
        const added = b.slice(j, cj).join("");
        if (removed !== "" || added !== "") {
            segments.push({
                kind: "choice",
                current: removed,
                other: added,
                picks: ["current"],
            });
        }
        if (ci < a.length) {
            addSame(a[ci]);
        }
        i = ci + 1;
        j = cj + 1;
    }
    return segments;
}

/** Builds the choices of a note, with the current version picked. */
function buildChoice(note: IConflictNote, key: string): IConflictChoice {
    const lines: IChoiceLine[] = [];
    for (const change of lineChanges(note.current, note.other)) {
        if ("same" in change) {
            lines.push({
                segments: [{kind: "same", text: change.same}],
                hasCurrent: true,
                hasOther: true,
            });
            continue;
        }
        const {removed, added} = change;
        for (let k = 0; k < Math.max(removed.length, added.length); k++) {
            const hasCurrent = k < removed.length;
            const hasOther = k < added.length;
            lines.push({
                segments:
                    hasCurrent && hasOther
                        ? lineSegments(removed[k], added[k])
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
