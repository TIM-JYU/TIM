/**
 * Keeps Ctrl+S (Cmd+S on a Mac) from saving the page in the browser: on a
 * page of TIM that is hardly ever wanted, and it looks like a save of TIM.
 * The listener is the last one of the key, so where TIM saves with Ctrl+S,
 * as in the editors, that works as before. Ctrl+Shift+S and the menu of the
 * browser still save the page.
 */
window.addEventListener("keydown", (ev) => {
    if (
        (ev.ctrlKey || ev.metaKey) &&
        !ev.shiftKey &&
        !ev.altKey &&
        ev.code === "KeyS"
    ) {
        ev.preventDefault();
    }
});
