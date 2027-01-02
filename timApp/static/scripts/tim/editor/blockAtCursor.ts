/**
 * Finds the blocks of a Markdown text of TIM, so that the editor can show
 * the preview of only the block at the cursor when the text is long.
 *
 * The blocks are found as TIM splits a text: a block starts at a line that
 * begins with #- or a heading, or at a code fence (``` or ~~~), unless the
 * line follows a line of only #- attributes, which starts the same block.
 * The lines of a fence belong to the block of the fence, and the line after
 * a fence starts a new block. This is a close guess, not TIM's own parser.
 */

/**
 * A block of a text, from start to end as offsets of characters.
 */
export interface TextBlock {
    start: number;
    end: number;
}

const FENCE = /^(`{3,}|~{3,})/;
const HEADING = /^#{1,6}(\s|$)/;
const ATTRS_ONLY = /^#-\s*(\{.*\})?\s*$/;

/**
 * Splits a text into its blocks.
 *
 * @returns The blocks in their order; one block for a text without breaks.
 */
export function splitBlocks(text: string): TextBlock[] {
    const starts = [0];
    let fence: {char: string; len: number} | undefined;
    let afterFence = false;
    let prevAttrsOnly = false;
    let offset = 0;
    for (const line of text.split("\n")) {
        const atStart = offset === 0;
        if (fence) {
            const m = FENCE.exec(line);
            if (
                m?.[1].startsWith(fence.char) &&
                m[1].length >= fence.len &&
                line.slice(m[1].length).trim() === ""
            ) {
                fence = undefined;
                afterFence = true;
            }
        } else {
            const open = FENCE.exec(line);
            const breaks =
                afterFence && line.trim() !== ""
                    ? true
                    : line.startsWith("#-") ||
                      HEADING.test(line) ||
                      open != null;
            if (breaks && !atStart && !prevAttrsOnly) {
                starts.push(offset);
            }
            if (line.trim() !== "") {
                afterFence = false;
            }
            if (open) {
                fence = {char: open[1][0], len: open[1].length};
            }
            prevAttrsOnly = ATTRS_ONLY.test(line);
        }
        offset += line.length + 1;
    }
    return starts.map((start, i) => ({
        start,
        end: i + 1 < starts.length ? starts[i + 1] : text.length,
    }));
}

/**
 * Returns the index of the block that has the offset.
 */
export function blockIndexAt(blocks: TextBlock[], offset: number): number {
    for (let i = blocks.length - 1; i > 0; i--) {
        if (offset >= blocks[i].start) {
            return i;
        }
    }
    return 0;
}
