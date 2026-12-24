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

const SYNC_DELAY_MS = 100;

// An empty page of TIM, so that the window shows the address of TIM.
const MIRROR_PAGE = "/static/html/mirror.html";

// In a separate window, the window itself scrolls instead of the content.
// Elements that make sense only in the original panel can be hidden with the class mirror-window-hide.
const MIRROR_CSS = `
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
.mirror-window .draggable-content,
.mirror-window .draggable-content > *,
.mirror-window .draggable-content > * > pre {
    height: auto !important;
    max-height: none !important;
    overflow: visible !important;
}
`;

class MirrorWindow {
    private win?: Window;
    private target?: HTMLElement;
    private source?: HTMLElement;
    private observer?: MutationObserver;
    private syncTimer?: number;
    private copiedStyles = new Set<Element>();
    // The panel to mirror when the page of the window has loaded.
    private pending?: {source: HTMLElement; panelClass: string};

    constructor(private name: string) {}

    /**
     * Opens the window, or focuses it if it is already open.
     *
     * @returns False if the browser blocked the window.
     */
    open(source: HTMLElement, panelClass: string): boolean {
        if (!this.isOpen()) {
            const w = window.open(
                MIRROR_PAGE,
                "_blank",
                "popup,width=900,height=900"
            );
            if (!w) {
                return false;
            }
            this.win = w;
            this.target = undefined;
            this.pending = {source, panelClass};
            // The page loads after open returns; until then the window has
            // an empty document that the page then replaces.
            w.addEventListener(
                "load",
                () => {
                    this.init(w);
                    const p = this.pending;
                    this.pending = undefined;
                    if (p) {
                        this.connect(p.source, p.panelClass);
                    }
                },
                {once: true}
            );
            // The window cannot be updated after leaving the page.
            window.addEventListener("pagehide", () => w.close(), {
                once: true,
            });
        } else {
            this.connect(source, panelClass);
        }
        this.win?.focus();
        return true;
    }

    /**
     * Starts mirroring the given element, if the window is open.
     */
    connect(source: HTMLElement, panelClass: string) {
        this.stop();
        if (this.pending) {
            // The page of the window is still loading.
            this.pending = {source, panelClass};
            return;
        }
        if (!this.target || !this.isOpen()) {
            return;
        }
        this.source = source;
        // Styles of the content may depend on the class of the panel.
        this.target.parentElement!.className = panelClass;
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
        if (this.pending?.source === source) {
            this.pending = undefined;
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
        doc.head.append(base, style);
        doc.title = `${this.name} - ${document.title}`;
        doc.documentElement.className = document.documentElement.className;
        doc.body.className = document.body.className;
        doc.body.classList.add("mirror-window");

        const panel = doc.createElement("div");
        this.target = doc.createElement("div");
        this.target.className = "draggable-content";
        panel.append(this.target);
        doc.body.append(panel);

        this.copiedStyles.clear();
    }

    private sync() {
        if (!this.win || !this.target || !this.source || !this.isOpen()) {
            this.stop();
            return;
        }
        if (this.target.ownerDocument !== this.win.document) {
            // The user reloaded the window, which emptied it.
            this.init(this.win);
        }
        this.copyStyles(this.win.document);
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
