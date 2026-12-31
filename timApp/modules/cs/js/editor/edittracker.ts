/**
 * Edit tracking for csplugin editors (markup option `track`).
 *
 * Records how text is written (typing bursts, pastes, copies, cuts, drops, large inserts,
 * undo/redo, leaving the page, runs, resets) and sends the events in small batches to
 * the `/saveEditSteps` route, which appends them to a log file. A per-session summary
 * is also kept and sent with each answer (see `summary()`).
 *
 * While a session has edits that are not in a saved answer, its summary is also backed
 * up to localStorage. Such summaries are sent with the next answer of the same user and task, and
 * removed once saved or when they have not been updated for a while (`STORAGE_MAX_AGE_MS`).
 *
 * Pasted/copied text itself is never stored, only its length and a short hash.
 * Line endings are normalized to "\n" first, as editors do when inserting text.
 *
 * Event format: arrays `[type, dt, ...]`, dt = seconds since the previous event in this
 * session (0.1 s precision, computed from rounded elapsed time so that t0 + sum(dt) is exact).
 *   ["init", 0, len, hash]      text when tracking started
 *   ["k", dt, ins, del]         typing burst (chars inserted / deleted)
 *   ["p", dt, len, hash]        paste
 *   ["c", dt, len, hash]        copy inside the editor
 *   ["x", dt, len, hash]        cut inside the editor
 *   ["d", dt, len]              drop
 *   ["big", dt, len]            large insert without paste/drop event
 *   ["u", dt, ins, del]         undo (chars inserted / deleted by it)
 *   ["r", dt, ins, del]         redo (chars inserted / deleted by it)
 *   ["revert", dt, old, new]    unsaved changes reverted to the saved answer (text lengths)
 *   ["away", dt] / ["back", dt] window/tab left / returned
 *   ["run", dt, saved]          run (saved = 1 if the answer is saved)
 *   ["reset", dt]               reset code
 *   ["mode", dt, name]          editor switched ("normal" | "ace")
 */

import {getCookie, getStorage, setStorage} from "tim/util/utils";

type TrackEventT = (string | number)[];

export type EditTrackSummary = {
    t: number; // session start, epoch seconds
    n: number; // number of events so far (used for merging on the server)
    firstEdit?: number; // seconds from page load to first edit
    typed: number;
    deleted: number;
    paste: number; // pastes of text from outside this editor
    pasteChars: number;
    ownPaste: number; // pastes of text copied/cut in this editor during the session
    ownPasteChars: number; // characters in those pastes (not counted in pasteChars)
    drop: number;
    big: number;
    undo: number; // undo, redo and revert operations
    away: number;
    awaySec: number;
    maxPause: number; // longest gap between edits while on the page, seconds
};

const BURST_IDLE_MS = 2000;
const BIG_INSERT = 20;
const FLUSH_INTERVAL_MS = 30000; // also flushed immediately on away / pagehide / run / destroy
const MAX_QUEUE = 2000;
const TRACK_URL = "/saveEditSteps";
const STORAGE_PREFIX = "csTrack_";
export const STORAGE_MAX_AGE_MS = 7 * 24 * 3600 * 1000;

/** Converts "\r\n" and "\r" line endings to "\n". */
export function normalizeNewlines(s: string): string {
    return s.replace(/\r\n?/g, "\n");
}

/** 32-bit FNV-1a hash as 8 hex chars. */
export function shortHash(s: string): string {
    let h = 0x811c9dc5;
    for (let i = 0; i < s.length; i++) {
        // eslint-disable-next-line no-bitwise
        h ^= s.charCodeAt(i);
        h = Math.imul(h, 0x01000193);
    }
    // eslint-disable-next-line no-bitwise
    return (h >>> 0).toString(16).padStart(8, "0");
}

function nowTenths() {
    return Math.round(Date.now() / 100);
}

function isEditTrackSummary(s: unknown): s is EditTrackSummary {
    if (typeof s !== "object" || s === null) {
        return false;
    }
    const o = s as Record<string, unknown>;
    return typeof o.t === "number" && typeof o.n === "number";
}

/** A summary in localStorage; `exp` = time (epoch ms) after which it is removed. */
type StoredSummary = {exp: number; s: EditTrackSummary};

function isStoredSummary(s: unknown): s is StoredSummary {
    if (typeof s !== "object" || s === null) {
        return false;
    }
    const o = s as Record<string, unknown>;
    return typeof o.exp === "number" && isEditTrackSummary(o.s);
}

export type EditTrackStorageOptions = {
    userId: number;
    maxAgeMs: number; // how long an unsaved summary is kept after its last update
};

export class EditTracker {
    readonly sid = Math.random().toString(36).slice(2, 8);
    private readonly startTenths = nowTenths();
    private lastElapsed = 0; // tenths, elapsed at previous event
    private queue: TrackEventT[] = [];
    private eventCount = 0;
    private flushTimer?: number;
    private sending = false;
    private seq = 0; // batch number, for ordering lines in the log

    // Current typing burst
    private burst?: {start: number; last: number; ins: number; del: number};

    // Paste/drop just recorded; the matching insert from the editor is skipped.
    private expectedInsert = 0;

    private copiedHashes = new Set<string>();
    private editorKind?: string;

    private isAway = false;
    private awayStart = 0; // ms
    private awaySinceLastEdit = 0; // ms
    private lastEditMs?: number;

    private sum: EditTrackSummary;

    // Summaries of earlier sessions that were not saved with an answer, by session id
    private unsaved: Record<string, EditTrackSummary> = {};
    private readonly storagePrefix?: string; // localStorage key prefix for this user and task

    // Edits in this session (see noteEdit), and how many of them are in a saved answer.
    // The session is backed up to localStorage only while it has unsaved edits.
    private editCount = 0;
    private savedEditCount = 0;
    // Edit count at the time each summary() result was made, for answerSaved()
    private readonly summaryEdits = new WeakMap<object, number>();

    private readonly onVisibility = () => {
        if (document.visibilityState === "hidden") {
            this.away();
        } else {
            this.back();
        }
    };
    private readonly onBlur = () => this.away();
    private readonly onFocus = () => this.back();
    private readonly onPageHide = () => this.flush(true);

    /**
     * @param task Task id (doc_id.task_name)
     * @param initialText Editor text when tracking starts
     * @param storage Options for backing up unsaved summaries to localStorage;
     *     if not given, they are not backed up.
     */
    constructor(
        private readonly task: string,
        initialText: string,
        private readonly storage?: EditTrackStorageOptions
    ) {
        if (storage) {
            this.storagePrefix = `${STORAGE_PREFIX}${storage.userId}_${task}_`;
        }
        this.sum = {
            t: this.startTenths / 10,
            n: 0,
            typed: 0,
            deleted: 0,
            paste: 0,
            pasteChars: 0,
            ownPaste: 0,
            ownPasteChars: 0,
            drop: 0,
            big: 0,
            undo: 0,
            away: 0,
            awaySec: 0,
            maxPause: 0,
        };
        this.push(this.startTenths, [
            "init",
            initialText.length,
            shortHash(initialText),
        ]);
        this.loadUnsaved();
        document.addEventListener("visibilitychange", this.onVisibility);
        window.addEventListener("blur", this.onBlur);
        window.addEventListener("focus", this.onFocus);
        window.addEventListener("pagehide", this.onPageHide);
        this.flushTimer = window.setInterval(
            () => this.flush(false),
            FLUSH_INTERVAL_MS
        );
    }

    destroy() {
        document.removeEventListener("visibilitychange", this.onVisibility);
        window.removeEventListener("blur", this.onBlur);
        window.removeEventListener("focus", this.onFocus);
        window.removeEventListener("pagehide", this.onPageHide);
        if (this.flushTimer !== undefined) {
            window.clearInterval(this.flushTimer);
        }
        this.flush(true);
    }

    /**
     * Summary of this session and of earlier unsaved sessions, keyed by session id,
     * to be sent with an answer.
     */
    summary(): Record<string, EditTrackSummary> {
        const s = {...this.unsaved, [this.sid]: this.currentSummary()};
        this.summaryEdits.set(s, this.editCount);
        return s;
    }

    /**
     * Called after an answer with the given summary (the object `summary()` returned)
     * was saved. Its sessions are not sent again, and their localStorage copies are
     * removed: this session's unless it has been edited since `summary()`, earlier
     * sessions' unless they have been updated since (e.g. in another tab).
     */
    answerSaved(sent: Record<string, EditTrackSummary>) {
        for (const sid of Object.keys(sent)) {
            delete this.unsaved[sid];
        }
        const edits = this.summaryEdits.get(sent);
        if (edits !== undefined && this.sid in sent) {
            this.savedEditCount = Math.max(this.savedEditCount, edits);
        }
        if (!this.storagePrefix) {
            return;
        }
        try {
            for (const [sid, s] of Object.entries(sent)) {
                const key = this.storagePrefix + sid;
                const st = getStorage(key);
                if (!isStoredSummary(st)) {
                    continue;
                }
                const saved =
                    sid === this.sid
                        ? this.editCount <= this.savedEditCount
                        : st.s.n <= s.n;
                if (saved) {
                    window.localStorage.removeItem(key);
                }
            }
        } catch (e) {
            // ignore
        }
    }

    private currentSummary(): EditTrackSummary {
        return {...this.sum, n: this.eventCount};
    }

    // ---- localStorage backup ---------------------------------------------

    /**
     * Loads summaries of earlier sessions of this user and task that were not saved.
     * Expired and invalid summaries of all tasks are removed, so that summaries of
     * tasks that are not opened again (e.g. exams) don't stay in localStorage.
     */
    private loadUnsaved() {
        const prefix = this.storagePrefix;
        if (!prefix) {
            return;
        }
        try {
            const keys: string[] = [];
            for (let i = 0; i < window.localStorage.length; i++) {
                const key = window.localStorage.key(i);
                if (key?.startsWith(STORAGE_PREFIX)) {
                    keys.push(key);
                }
            }
            const now = Date.now();
            for (const key of keys) {
                const st = getStorage(key);
                if (!isStoredSummary(st) || st.exp < now) {
                    window.localStorage.removeItem(key);
                    continue;
                }
                // Session ids have no "_". If the rest of the key does, it is for another
                // task (e.g. "task_2" when this is "task").
                const sid = key.slice(prefix.length);
                if (key.startsWith(prefix) && !sid.includes("_")) {
                    this.unsaved[sid] = st.s;
                }
            }
        } catch (e) {
            // localStorage unavailable; only this session is tracked.
        }
    }

    /**
     * Backs up this session's summary to localStorage so it survives a reload without
     * saving. Sessions without edits since the last saved answer are not stored, so
     * that a saved session is not sent again with the next answer.
     */
    private storeSummary() {
        if (
            !this.storage ||
            !this.storagePrefix ||
            this.editCount <= this.savedEditCount
        ) {
            return;
        }
        const st: StoredSummary = {
            exp: Date.now() + this.storage.maxAgeMs,
            s: this.currentSummary(),
        };
        try {
            setStorage(this.storagePrefix + this.sid, st);
            console.log(
                `localStorage: for task ${this.task}`,
                getStorage(this.storagePrefix + this.sid)
            );
        } catch (e) {
            // Storage unavailable or full; the summary is still sent with the next answer.
        }
    }

    // ---- recording -------------------------------------------------------

    /** Adds an event that happened at time `atTenths` (epoch tenths). */
    private push(atTenths: number, rest: (string | number)[]) {
        const elapsed = Math.max(atTenths - this.startTenths, this.lastElapsed);
        const dt = (elapsed - this.lastElapsed) / 10;
        this.lastElapsed = elapsed;
        const [type, ...args] = rest;
        this.queue.push([type, dt, ...args]);
        if (this.queue.length > MAX_QUEUE) {
            this.queue.splice(0, this.queue.length - MAX_QUEUE);
        }
        this.eventCount++;
    }

    /** Closes the current typing burst (if any) and records other events after it. */
    private closeBurst() {
        if (!this.burst) {
            return;
        }
        const b = this.burst;
        this.burst = undefined;
        this.push(b.start, ["k", b.ins, b.del]);
    }

    private event(...rest: (string | number)[]) {
        this.closeBurst();
        this.push(nowTenths(), rest);
    }

    /**
     * Book-keeping for an edit: count of edits (for the localStorage backup), and for
     * the summary the first edit and pauses between edits.
     */
    private noteEdit() {
        this.editCount++;
        const now = Date.now();
        if (this.sum.firstEdit === undefined) {
            this.sum.firstEdit = Math.round(now / 100 - this.startTenths) / 10;
        }
        if (this.lastEditMs !== undefined) {
            const pause =
                (now - this.lastEditMs - this.awaySinceLastEdit) / 1000;
            this.sum.maxPause = Math.max(
                this.sum.maxPause,
                Math.round(pause * 10) / 10
            );
        }
        this.lastEditMs = now;
        this.awaySinceLastEdit = 0;
    }

    /** Called by an editor when it becomes active. Records editor switches. */
    attached(kind: "normal" | "ace") {
        if (this.editorKind !== undefined && this.editorKind !== kind) {
            this.event("mode", kind);
        }
        this.editorKind = kind;
    }

    /**
     * Text changed by the user (typing, deleting, autocomplete...).
     * Inserts that belong to a just-recorded paste/drop are skipped.
     */
    changed(ins: number, del: number) {
        if (ins > 0 && this.expectedInsert > 0) {
            if (ins === this.expectedInsert) {
                this.expectedInsert = 0;
                ins = 0;
            } else {
                this.expectedInsert = 0;
            }
        }
        if (ins === 0 && del === 0) {
            return;
        }
        this.noteEdit();
        if (ins >= BIG_INSERT) {
            this.sum.big++;
            this.event("big", ins);
            ins = 0;
            if (del === 0) {
                return;
            }
        }
        this.sum.typed += ins;
        this.sum.deleted += del;
        const now = nowTenths();
        if (this.burst && (now - this.burst.last) * 100 > BURST_IDLE_MS) {
            this.closeBurst();
        }
        if (!this.burst) {
            this.burst = {start: now, last: now, ins: 0, del: 0};
        }
        this.burst.ins += ins;
        this.burst.del += del;
        this.burst.last = now;
    }

    paste(text: string, expectInsert: boolean) {
        text = normalizeNewlines(text);
        const h = shortHash(text);
        this.noteEdit();
        if (this.copiedHashes.has(h)) {
            this.sum.ownPaste++;
            this.sum.ownPasteChars += text.length;
        } else {
            this.sum.paste++;
            this.sum.pasteChars += text.length;
        }
        this.event("p", text.length, h);
        this.expectedInsert = expectInsert ? text.length : 0;
    }

    copy(text: string) {
        if (!text) {
            return;
        }
        text = normalizeNewlines(text);
        const h = shortHash(text);
        this.copiedHashes.add(h);
        this.event("c", text.length, h);
    }

    cut(text: string) {
        if (!text) {
            return;
        }
        text = normalizeNewlines(text);
        const h = shortHash(text);
        this.copiedHashes.add(h);
        this.event("x", text.length, h);
    }

    drop(len: number, expectInsert: boolean) {
        this.noteEdit();
        this.sum.drop++;
        this.event("d", len);
        this.expectedInsert = expectInsert ? len : 0;
    }

    /** Undo in the editor; its text changes are not counted as typing. */
    undo(ins: number, del: number) {
        this.noteEdit();
        this.sum.undo++;
        this.event("u", ins, del);
    }

    /** Redo in the editor; its text changes are not counted as typing. */
    redo(ins: number, del: number) {
        this.noteEdit();
        this.sum.undo++;
        this.event("r", ins, del);
    }

    /** Unsaved changes were reverted to the saved answer (e.g. the plugin's Undo link). */
    revert(oldLen: number, newLen: number) {
        this.noteEdit();
        this.sum.undo++;
        this.event("revert", oldLen, newLen);
    }

    run(saved: boolean) {
        this.event("run", saved ? 1 : 0);
        this.flush(false);
    }

    reset() {
        this.event("reset");
    }

    private away() {
        if (this.isAway) {
            return;
        }
        this.isAway = true;
        this.awayStart = Date.now();
        this.sum.away++;
        this.event("away");
        this.flush(false);
    }

    private back() {
        if (!this.isAway) {
            return;
        }
        this.isAway = false;
        const ms = Date.now() - this.awayStart;
        this.awaySinceLastEdit += ms;
        this.sum.awaySec = Math.round(this.sum.awaySec * 10 + ms / 100) / 10;
        this.event("back");
    }

    // ---- sending ---------------------------------------------------------

    /**
     * Backs up the summary to localStorage (if it has unsaved edits) and sends queued
     * events. A burst still in progress is kept unless it has been idle long enough or
     * the page is going away (`final`).
     */
    flush(final: boolean) {
        if (
            this.burst &&
            (final || (nowTenths() - this.burst.last) * 100 > BURST_IDLE_MS)
        ) {
            this.closeBurst();
        }
        this.storeSummary();
        if (this.queue.length === 0 || (this.sending && !final)) {
            return;
        }
        const ev = this.queue;
        this.queue = [];
        const body = JSON.stringify({
            task: this.task,
            sid: this.sid,
            seq: this.seq++,
            t0: this.startTenths / 10,
            ev: ev,
        });
        this.sending = true;
        fetch(TRACK_URL, {
            method: "POST",
            keepalive: true,
            credentials: "same-origin",
            headers: {
                "Content-Type": "application/json",
                "X-XSRF-TOKEN": getCookie("XSRF-TOKEN") ?? "",
            },
            body: body,
        })
            .then((r) => {
                if (!r.ok) {
                    this.requeue(ev);
                }
            })
            .catch(() => this.requeue(ev))
            .finally(() => {
                this.sending = false;
            });
    }

    private requeue(ev: TrackEventT[]) {
        this.queue = ev.concat(this.queue);
        if (this.queue.length > MAX_QUEUE) {
            this.queue.splice(0, this.queue.length - MAX_QUEUE);
        }
    }
}
