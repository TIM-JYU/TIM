/**
 * Selects a part of the text of a text area and scrolls it to the view.
 * Selecting alone does not scroll in all browsers, so the height of the text
 * above is measured with a hidden copy of the area.
 * @param area The text area.
 * @param start The start of the part.
 * @param end The end of the part.
 */
export function selectInTextArea(
    area: HTMLTextAreaElement,
    start: number,
    end: number
) {
    const copy = area.cloneNode() as HTMLTextAreaElement;
    copy.style.position = "absolute";
    copy.style.visibility = "hidden";
    copy.style.height = "0";
    copy.style.width = `${area.clientWidth}px`;
    copy.value = area.value.substring(0, start);
    area.parentElement?.appendChild(copy);
    const above = copy.scrollHeight;
    copy.remove();
    area.focus({preventScroll: true});
    area.setSelectionRange(start, end);
    const lineHeight = parseFloat(getComputedStyle(area).lineHeight) || 20;
    area.scrollTop = Math.max(0, above - 2 * lineHeight);
    area.scrollIntoView({block: "nearest"});
}
