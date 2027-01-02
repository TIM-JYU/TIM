/**
 * Mirrors the content of a draggable panel to a separate browser window,
 * so that it can be moved to another screen.
 *
 * The original content stays in the panel and works as before. The separate window
 * is a read-only copy of it that is updated whenever the original changes.
 *
 * Windows are identified by name. A window is left open when its panel is destroyed,
 * and the next panel that has the same name continues using it. For example, the preview
 * window of the paragraph editor stays open from one paragraph to the next.
 */

import {$rootScope} from "tim/util/ngimport";

const SYNC_DELAY_MS = 100;

// An empty page of TIM, so that the window shows the address of TIM. Its
// script (mirror.js) tells this page when the window has loaded, and again
// when this page is loaded anew, as after a reload, so that the window can
// be used again without asking anything all the time.
const MIRROR_PAGE = "/static/html/mirror.html";
const CHANNEL_NAME = "tim-mirror";
// Window names are tim-window:<kind>[:<number>]. The size and place of a
// window are saved by its kind, so there is one saved item for each kind.
const WINDOW_PREFIX = "tim-window:";
const BOUNDS_PREFIX = "timWindow:";
const SOURCE_KIND = "source";
// How far a new window of a kind is moved from the one opened before it.
const CASCADE = 30;
const LOAD_TIMEOUT_MS = 10000;
// How long after its page is left a window is seen to be closed.
const CLOSE_CHECK_MS = 300;

// The close button is in the top right corner, above the text, and
// scrolls away with it. It has the colours of the text.
const CLOSE_CSS = `
body {
    position: relative;
    padding-top: 1.8em !important;
}
[data-tim-close-all] {
    position: absolute;
    top: 0.1em;
    right: 0.2em;
    padding: 0 0.2em;
    border: none;
    background: none;
    color: inherit;
    font-size: 1.5em;
    line-height: 1;
    opacity: 0.6;
    cursor: pointer;
}
[data-tim-close-all]:hover,
[data-tim-close-all]:focus-visible {
    opacity: 1;
}
`;

// In a separate window, the window itself scrolls instead of the content.
// Elements that make sense only in the original panel can be hidden with the class mirror-window-hide.
const MIRROR_CSS = `${CLOSE_CSS}
body.mirror-window {
    margin: 0;
    padding: 1em;
    height: auto;
    overflow: auto;
}
.mirror-window .mirror-window-hide,
.mirror-window .draghandle,
.mirror-window .resizehandle {
    display: none;
}
/* The frames tell the panels apart from the editor; a window needs none. */
.mirror-window .previewcontent,
.mirror-window .previeworiginalcontent,
.mirror-window .border {
    border: none;
}
/* As wide as in the document, not as the panel (fullsize). */
.mirror-window .paragraphs.fullsize {
    max-width: var(--paragraph-preferred-width);
}
.mirror-window .draggable-content,
.mirror-window .draggable-content > *,
.mirror-window .draggable-content > * > pre {
    height: auto !important;
    max-height: none !important;
    overflow: visible !important;
}
`;

interface Bounds {
    left: number;
    top: number;
    width: number;
    height: number;
}

/**
 * Returns the kind of a window of this module, from its name.
 */
function windowKind(name: string): string | undefined {
    if (!name.startsWith(WINDOW_PREFIX)) {
        return undefined;
    }
    return name.slice(WINDOW_PREFIX.length).split(":")[0];
}

/**
 * Returns the size and place where a window of a kind was last, moved by
 * the given steps, as far as they are saved.
 */
function savedBounds(kind: string, steps: number): Bounds {
    let b: Bounds = {left: NaN, top: NaN, width: 900, height: 900};
    try {
        const saved = window.localStorage.getItem(BOUNDS_PREFIX + kind);
        if (saved) {
            b = {...b, ...(JSON.parse(saved) as Partial<Bounds>)};
        }
    } catch {
        // Saved bounds are only a help.
    }
    return {...b, left: b.left + steps * CASCADE, top: b.top + steps * CASCADE};
}

/**
 * Returns the features of window.open for a new window of a kind: the size
 * and place where a window of the kind was last, moved by the given steps.
 */
function windowFeatures(kind: string, steps: number): string {
    const b = savedBounds(kind, steps);
    const parts = ["popup", `width=${b.width}`, `height=${b.height}`];
    if (Number.isFinite(b.left) && Number.isFinite(b.top)) {
        parts.push(`left=${b.left}`, `top=${b.top}`);
    }
    return parts.join(",");
}

// Whether the user has let this site place windows on all screens. Without
// it, Chrome opens a window on the screen of this page, wherever it was.
let screensAllowed = false;
try {
    void navigator.permissions
        .query({name: "window-management" as PermissionName})
        .then((status) => {
            screensAllowed = status.state === "granted";
            status.onchange = () => {
                screensAllowed = status.state === "granted";
            };
        })
        .catch(() => undefined);
} catch {
    // The browser does not know the permission.
}

/**
 * Asks once for the permission to place windows on all screens, if there
 * are several and the permission is not given yet.
 *
 * @returns Whether it was given, or undefined if it was not asked.
 */
function askScreens(): Promise<boolean> | undefined {
    const w = window as Window & {getScreenDetails?: () => Promise<unknown>};
    const extended = (window.screen as Screen & {isExtended?: boolean})
        .isExtended;
    if (screensAllowed || extended !== true || !w.getScreenDetails) {
        return undefined;
    }
    return w.getScreenDetails().then(
        () => {
            screensAllowed = true;
            return true;
        },
        () => false
    );
}

/**
 * Opens a window of a kind where a window of the kind was last. The first
 * time it may need the permission to use all screens; the window is then
 * moved there when the user gives it.
 *
 * @returns The window, or null if the browser blocked it.
 */
function openWindow(name: string, kind: string, steps: number): Window | null {
    // Asked before the window is opened, as both need the click.
    const asking = askScreens();
    const w = window.open(MIRROR_PAGE, name, windowFeatures(kind, steps));
    if (w && asking) {
        void asking.then((allowed) => {
            const b = savedBounds(kind, steps);
            if (
                allowed &&
                !w.closed &&
                Number.isFinite(b.left) &&
                Number.isFinite(b.top)
            ) {
                w.moveTo(b.left, b.top);
            }
        });
    }
    return w;
}

// Windows being opened, by name, until their page tells it has loaded.
const loading = new Map<string, (w: Window) => void>();

// A panel to mirror: its content, its classes and its current caption.
interface Panel {
    source: HTMLElement;
    panelClass: string;
    caption?: () => string;
}

// Elements that the separate windows close with (see mirror.js).
const CLOSE_ALL_ATTR = "data-tim-close-all";

/**
 * Returns a button that closes all the separate windows of TIM. mirror.js
 * in each window handles its click, so it works also after this page is
 * left.
 */
function closeAllButton(doc: Document): HTMLElement {
    const button = doc.createElement("button");
    button.type = "button";
    button.setAttribute(CLOSE_ALL_ATTR, "");
    button.textContent = "\u00d7";
    button.setAttribute(
        "aria-label",
        $localize`:@@mirrorWindowCloseAll:Close all windows`
    );
    button.title = $localize`:@@mirrorWindowCloseAllTitle:Close all windows (Shift+Esc). Esc closes this window.`;
    return button;
}

class MirrorWindow {
    private win?: Window;
    private target?: HTMLElement;
    private source?: HTMLElement;
    // The panel to mirror; kept while the window is not open or not loaded.
    private wanted?: Panel;
    private observer?: MutationObserver;
    private syncTimer?: number;
    private copiedStyles = new Set<Element>();
    // Copies the styles that this page gets while the window is open, as
    // those that a component adds when it is first used.
    private headObserver?: MutationObserver;
    // Set when the owner of the panel builds the content of the window
    // itself instead of copying the panel; called when the window is ready.
    private onReady?: () => void;
    // Called when the window has closed.
    private onClosed?: () => void;

    constructor(private name: string) {}

    /**
     * Lets the owner of the panel build the content of the window itself,
     * as a preview with working plugins, instead of a copy of the panel's
     * HTML, which lacks the state of plugins (code fields, frames).
     *
     * @param onReady Called when the window is ready for the content: on
     *     opening and reloading it, and on a reload of this page.
     * @param onClosed Called when the window has closed.
     */
    buildContent(onReady: () => void, onClosed?: () => void) {
        this.onReady = onReady;
        this.onClosed = onClosed;
    }

    /**
     * Called when the page of the window is left: tells the owner if the
     * window was closed, not reloaded.
     */
    pageLeft(w: Window) {
        window.setTimeout(() => {
            if (this.win === w && w.closed) {
                this.stop();
                this.target = undefined;
                this.onClosed?.();
                // The buttons of the panels show whether the window is open.
                $rootScope.$applyAsync();
            }
        }, CLOSE_CHECK_MS);
    }

    /**
     * Returns the element of the window that matches the selector, to build
     * content into, or undefined if the window is not open or not ready.
     * Styles that the page has got meanwhile are copied to the window.
     */
    contentTarget(selector: string): HTMLElement | undefined {
        if (!this.win || !this.target || !this.isOpen() || !this.onReady) {
            return undefined;
        }
        if (this.target.ownerDocument !== this.win.document) {
            return undefined;
        }
        this.copyStyles(this.win.document);
        this.setTitle();
        return this.target.querySelector<HTMLElement>(selector) ?? undefined;
    }

    /**
     * Copies to the window the styles that the page has got since the last
     * copy, as those of a plugin that a build has just loaded.
     */
    copyNewStyles() {
        if (this.win && this.isOpen()) {
            this.copyStyles(this.win.document);
        }
    }

    /**
     * Brings the window to the front, if it is open.
     */
    show() {
        if (this.isOpen()) {
            this.win!.focus();
        }
    }

    /**
     * Runs a build of the content, keeping the place to which the window
     * was scrolled.
     */
    async keepScroll(build: () => Promise<unknown>) {
        const scrollPos = this.win?.scrollY ?? 0;
        await build();
        this.win?.scrollTo(0, scrollPos);
    }

    /**
     * Tells whether the window is open.
     */
    isShown(): boolean {
        return this.isOpen();
    }

    /**
     * Closes the window, so that its content is in its panel again. Its
     * place is kept for the next time.
     */
    close() {
        const w = this.win;
        if (!w || w.closed) {
            return;
        }
        // Not adopted again, and not seen closed a second time by pageLeft.
        this.win = undefined;
        this.wanted = undefined;
        this.stop();
        this.target = undefined;
        w.close();
        this.onClosed?.();
    }

    /**
     * Opens the window, or focuses it if it is already open.
     *
     * @returns False if the browser blocked the window.
     */
    open(
        source: HTMLElement,
        panelClass: string,
        caption?: () => string
    ): boolean {
        this.wanted = {source, panelClass, caption};
        if (!this.isOpen()) {
            const w = openWindow(WINDOW_PREFIX + this.name, this.name, 0);
            if (!w) {
                return false;
            }
            // The page loads after open returns; mirror.js then calls adopt.
            this.win = w;
            this.target = undefined;
        } else {
            this.connect(source, panelClass, caption);
        }
        this.win?.focus();
        return true;
    }

    /**
     * Uses a window of this name whose page has loaded: one just opened,
     * one reloaded, or one left open by an earlier page of this tab.
     */
    adopt(w: Window) {
        if (this.win === w && this.target?.ownerDocument === w.document) {
            return;
        }
        this.stop();
        this.win = w;
        this.init(w);
        if (this.wanted) {
            const {source, panelClass, caption} = this.wanted;
            this.connect(source, panelClass, caption);
        }
    }

    /**
     * Starts mirroring the given element, if the window is open.
     */
    connect(source: HTMLElement, panelClass: string, caption?: () => string) {
        this.stop();
        this.wanted = {source, panelClass, caption};
        if (!this.target || !this.isOpen()) {
            return;
        }
        this.source = source;
        // Styles of the content may depend on the class of the panel.
        this.target.parentElement!.className = panelClass;
        if (this.onReady) {
            // The owner builds the content into empty copies of the
            // elements of the panel.
            this.copyStyles(this.win!.document);
            this.setTitle();
            this.target.replaceChildren(
                ...Array.from(source.children, (c) =>
                    this.win!.document.importNode(c, false)
                )
            );
            this.onReady();
            return;
        }
        // Observing the element also catches content that is rendered later (e.g. math and plugins).
        this.observer = new MutationObserver(() => {
            window.clearTimeout(this.syncTimer);
            this.syncTimer = window.setTimeout(
                () => this.sync(),
                SYNC_DELAY_MS
            );
        });
        this.observer.observe(source, {
            attributes: true,
            characterData: true,
            childList: true,
            subtree: true,
        });
        this.sync();
    }

    /**
     * Stops mirroring the given element. The window is left open.
     * Does nothing if the window already mirrors some other element.
     */
    disconnect(source: HTMLElement) {
        if (this.wanted?.source === source) {
            this.wanted = undefined;
        }
        if (this.source === source) {
            this.stop();
        }
    }

    private stop() {
        this.observer?.disconnect();
        this.observer = undefined;
        this.source = undefined;
        window.clearTimeout(this.syncTimer);
    }

    private isOpen() {
        return this.win != null && !this.win.closed;
    }

    private init(w: Window) {
        const doc = w.document;
        // Makes relative links and images work.
        const base = doc.createElement("base");
        base.href = document.baseURI;
        const style = doc.createElement("style");
        style.textContent = MIRROR_CSS;
        // An earlier page may have filled the window.
        doc.head.replaceChildren(base, style);
        this.setTitle();
        doc.documentElement.className = document.documentElement.className;
        doc.body.className = document.body.className;
        doc.body.classList.add("mirror-window");

        const panel = doc.createElement("div");
        this.target = doc.createElement("div");
        this.target.className = "draggable-content";
        panel.append(this.target);
        doc.body.replaceChildren(closeAllButton(doc), panel);

        this.copiedStyles.clear();
        this.headObserver?.disconnect();
        this.headObserver = new MutationObserver(() => {
            if (this.win && this.isOpen()) {
                this.copyStyles(this.win.document);
            } else {
                this.headObserver?.disconnect();
                this.headObserver = undefined;
            }
        });
        this.headObserver.observe(document.head, {childList: true});
    }

    /**
     * Shows the caption of the panel as the title of the window.
     */
    private setTitle() {
        if (!this.win) {
            return;
        }
        const caption = this.wanted?.caption?.().trim();
        const title = `${caption ? caption : this.name} - ${document.title}`;
        if (this.win.document.title !== title) {
            this.win.document.title = title;
        }
    }

    private sync() {
        if (!this.win || !this.target || !this.source || !this.isOpen()) {
            this.stop();
            return;
        }
        this.copyStyles(this.win.document);
        // The caption may change with the content, such as a count.
        this.setTitle();
        const html = this.source.innerHTML;
        if (this.target.innerHTML !== html) {
            const scrollPos = this.win.scrollY;
            this.target.innerHTML = html;
            this.win.scrollTo(0, scrollPos);
        }
    }

    /**
     * Copies styles that have not been copied yet. Plugins may add new styles at any time.
     */
    private copyStyles(doc: Document) {
        document
            .querySelectorAll("link[rel~=stylesheet], style")
            .forEach((style) => {
                if (!this.copiedStyles.has(style)) {
                    this.copiedStyles.add(style);
                    doc.head.append(doc.importNode(style, true));
                }
            });
    }
}

const mirrorWindows = new Map<string, MirrorWindow>();

/**
 * Returns the mirror window that has the given name. Does not open it.
 */
export function getMirrorWindow(name: string): MirrorWindow {
    let w = mirrorWindows.get(name);
    if (!w) {
        w = new MirrorWindow(name);
        mirrorWindows.set(name, w);
    }
    return w;
}

/**
 * Called by mirror.js in a window that this tab opened, when the page of
 * the window has loaded or this page has loaded anew.
 */
function attachWindow(w: Window) {
    const name = w.name;
    const done = loading.get(name);
    if (done) {
        loading.delete(name);
        done(w);
        return;
    }
    const kind = windowKind(name);
    if (kind !== undefined && kind !== SOURCE_KIND) {
        getMirrorWindow(kind).adopt(w);
    }
}

/**
 * Called by mirror.js when the page of a window is left, as when it closes.
 */
function windowLeft(w: Window) {
    const kind = windowKind(w.name);
    if (kind !== undefined) {
        mirrorWindows.get(kind)?.pageLeft(w);
    }
}

const hooks = window as Window & {
    timAttachWindow?: (w: Window) => void;
    timWindowLeft?: (w: Window) => void;
};
hooks.timAttachWindow = attachWindow;
hooks.timWindowLeft = windowLeft;
// Windows left open by an earlier page of this tab answer this.
try {
    const channel = new BroadcastChannel(CHANNEL_NAME);
    channel.postMessage("page");
    channel.close();
} catch {
    // Without BroadcastChannel such windows are not used again.
}

/**
 * Tells whether a separate window is of use: it is, if it can be put beside
 * the browser, on another screen or on the same screen when the browser does
 * not fill it. Chromium browsers tell whether there are several screens;
 * other browsers do not. Phones and tablets open a window as a tab, so there
 * it is offered only with several screens.
 */
export function canUseSeparateWindow(): boolean {
    const extended = (window.screen as Screen & {isExtended?: boolean})
        .isExtended;
    if (extended === true) {
        return true;
    }
    if (window.matchMedia("(pointer: coarse)").matches) {
        return false;
    }
    // Room for a window beside the browser, more than the edges of a
    // maximized browser.
    const room = 200;
    return (
        window.outerWidth < window.screen.availWidth - room ||
        window.outerHeight < window.screen.availHeight - room
    );
}

const TEXT_WINDOW_CSS = `${CLOSE_CSS}
body {
    margin: 0;
    padding: 1em;
}
pre {
    margin: 0;
    white-space: pre-wrap;
}
`;

// Source windows opened by this page, to place each beside the one before.
let sourceWindows = 0;

/**
 * Opens a new separate window for a text, such as the source of a block.
 * Each call opens a window of its own, so that several texts can be seen
 * at once. The text is given later, so that the window can be opened at
 * once on a click; otherwise the browser may block it.
 *
 * @returns A function that shows a title and a text in the window and
 *     tells whether it could (it closes the window if it could not), and a
 *     function that closes the window; undefined if the browser blocked it.
 */
export function showTextWindow():
    | {
          show: (title: string, text: string) => Promise<boolean>;
          close: () => void;
      }
    | undefined {
    const name = `${WINDOW_PREFIX}${SOURCE_KIND}:${Date.now()}`;
    const loaded = new Promise<Window | undefined>((resolve) => {
        loading.set(name, resolve);
        window.setTimeout(() => {
            loading.delete(name);
            resolve(undefined);
        }, LOAD_TIMEOUT_MS);
    });
    const win = openWindow(name, SOURCE_KIND, sourceWindows);
    if (!win) {
        loading.delete(name);
        return undefined;
    }
    sourceWindows++;
    win.focus();
    const show = async (title: string, text: string) => {
        const w = await loaded;
        if (!w || w.closed) {
            win.close();
            return false;
        }
        const doc = w.document;
        const style = doc.createElement("style");
        style.textContent = TEXT_WINDOW_CSS;
        const pre = doc.createElement("pre");
        // As text, so that nothing in it runs.
        pre.textContent = text;
        doc.head.replaceChildren(style);
        doc.body.replaceChildren(closeAllButton(doc), pre);
        // After the head is replaced, which would drop the title element.
        doc.title = `${title} - ${document.title}`;
        return true;
    };
    return {show, close: () => win.close()};
}
