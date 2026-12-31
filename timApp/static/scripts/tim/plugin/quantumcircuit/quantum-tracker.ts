/**
 * Circuit tracking for the quantum circuit plugin (markup option `track`).
 *
 * Records every change the user makes to the gates on the board and to the input values of
 * the qubits, and saves them with the answer. Works like the drag tracking in imagex: the log is a list of sessions, one per
 * page load (window) that had at least one event. Logs accumulate over answers; the server
 * merges them by session id (see track_utils.py).
 *
 * A session with unsaved events is backed up to localStorage, so that it survives a reload
 * and is sent with the next answer of the same user and task.
 *
 * Positions are [qubit, time], both starting from 0, as `target` and `time` in the saved
 * circuit. dt = seconds since the previous event in the same session (for the first event:
 * since session start), 0.1 s precision.
 *
 * To get the circuit at any point of a session, start from `init` and apply the changes of
 * each event in order (see TrackChange).
 */

import type {GatePos} from "tim/plugin/quantumcircuit/quantum-circuit-board.component";
import type {Cell, QuantumBoard} from "tim/plugin/quantumcircuit/quantum-board";
import {
    Control,
    Gate,
    MultiQubitGate,
    MultiQubitGateCell,
    Swap,
} from "tim/plugin/quantumcircuit/quantum-board";
import type {Qubit} from "tim/plugin/quantumcircuit/qubit";
import {getStorage, setStorage} from "tim/util/utils";

/**
 * Contents of one cell of the board: [qubit, time, name, other qubit].
 *   [q, t, null]             empty
 *   [q, t, "H"]              gate. A multi-qubit gate fills also the next cells, as many as
 *                            its size (see `sizes` in TrackSession).
 *   [q, t, "swap", q2]       swap, the other end is at q2
 *   [q, t, "control", q2]    control (or "antiControl") of the gate at q2
 */
export type TrackCell =
    | [number, number, string | null]
    | [number, number, string, number];

/** Input value of a qubit: [qubit, 0 or 1]. */
export type TrackQubit = [number, number];

/**
 * A gate or an input value was changed. The last value is always dt.
 *   ["add", gate, q, t, dt]              gate dragged from the menu to [q, t]
 *   ["move", gate, q1, t1, q2, t2, dt]   gate dragged from [q1, t1] to [q2, t2]
 *   ["remove", gate, q, t, dt]           gate dragged off the board from [q, t]
 *   ["toggle", q, value, dt]             input value of qubit q changed to value
 *
 * The gate disappears from its old position and appears in the new one. If the action had any
 * other effects, there is a list of cells (TrackCell[]) before dt. It has the new contents of
 * all cells that differ from the above, so applying it last always gives the exact circuit.
 * For example:
 *   ["add", "control", 1, 2, [[1, 2, "control", 0]], dt]   the control is for the gate at 0
 *   ["remove", "H", 0, 2, [[1, 2, null]], dt]              its control was removed too
 *
 * The position of a multi-qubit gate is its first qubit, also if it was dragged by another one.
 */
export type TrackChange = (string | number | TrackCell[])[];

// Back to the initial circuit and inputs. Has the cells and qubits that changed, with their
// new contents.
export type TrackResetEvent = {
    type: "reset";
    dt: number;
    cells: TrackCell[];
    qubits: TrackQubit[];
};

// This window's circuit was saved as the answer at this point.
export type TrackSaveEvent = {type: "save"; dt: number};

export type TrackEvent = TrackChange | TrackResetEvent | TrackSaveEvent;

export type TrackSession = {
    id: string; // random id, used for merging sessions
    // Time when the plugin was loaded, epoch seconds with 0.1 s precision.
    // Event time = t + sum of dt so far (exact, see pushEvent).
    t: number;
    // Non-empty cells and the input values of all qubits when the plugin was loaded
    // (after the saved answer is applied).
    // If events have been dropped: the state after them. Missing if all were dropped.
    init?: {cells: TrackCell[]; qubits: TrackQubit[]};
    // Sizes of the multi-qubit gates that have been on the board: {name: number of qubits}.
    // Missing if there were none.
    sizes?: Record<string, number>;
    e: TrackEvent[];
    // Number of events dropped from the beginning of the session. Set by the server if the
    // answer would have been too large to save (see trim_track_log in track_log.py).
    dropped?: number;
};

type GateAction =
    | {type: "add"; gate: string; to: GatePos}
    | {type: "move"; from: GatePos; to: GatePos}
    | {type: "remove"; from: GatePos};

/** What the user did. */
export type TrackAction =
    | GateAction
    | {type: "toggle"; qubit: number}
    | {type: "reset"};

/** A save in progress: the log to send with the answer, and its save marker. */
export type TrackedSave = {log: TrackSession[]; marker: TrackSaveEvent};

function nowTenths() {
    return Math.round(Date.now() / 100);
}

function roundTenths(seconds: number) {
    return Math.round(seconds * 10) / 10;
}

function isTrackSession(s: unknown): s is TrackSession {
    if (typeof s !== "object" || s === null) {
        return false;
    }
    const o = s as Record<string, unknown>;
    return (
        typeof o.id === "string" &&
        typeof o.t === "number" &&
        Array.isArray(o.e) &&
        (o.init === undefined || typeof o.init === "object") &&
        (o.dropped === undefined || typeof o.dropped === "number")
    );
}

/** Number of events recorded in the session, including those dropped by the server. */
function eventCount(s: TrackSession) {
    return s.e.length + (s.dropped ?? 0);
}

/**
 * Union of sessions by id, sorted by start time. For duplicates, keeps the copy with more
 * recorded events, or if equally many, the one with fewer dropped events.
 */
function mergeTrackSessions(...logs: TrackSession[][]): TrackSession[] {
    const byId = new Map<string, TrackSession>();
    for (const s of logs.flat()) {
        const prev = byId.get(s.id);
        if (
            !prev ||
            eventCount(s) > eventCount(prev) ||
            (eventCount(s) === eventCount(prev) && s.e.length > prev.e.length)
        ) {
            byId.set(s.id, s);
        }
    }
    return [...byId.values()].sort((a, b) => a.t - b.t);
}

function describeCell(board: QuantumBoard, qubit: number, time: number) {
    const cell: Cell = board.board[qubit][time];
    let res: TrackCell = [qubit, time, null];
    if (cell instanceof Gate || cell instanceof MultiQubitGate) {
        res = [qubit, time, cell.name];
    } else if (cell instanceof MultiQubitGateCell) {
        // Another qubit of the gate that starts at cell.target. Usually not in the log,
        // because it follows from the size of the gate.
        const gate = board.board[cell.target]?.[time];
        const name = gate instanceof MultiQubitGate ? gate.name : "";
        res = [qubit, time, name, cell.target];
    } else if (cell instanceof Swap) {
        res = [qubit, time, "swap", cell.target];
    } else if (cell instanceof Control) {
        const name = cell.anti ? "antiControl" : "control";
        res = [qubit, time, name, cell.target];
    }
    return res;
}

function describeBoard(board: QuantumBoard): TrackCell[] {
    return board.board.flatMap((row, qubit) =>
        row.map((_, time) => describeCell(board, qubit, time))
    );
}

function describeQubits(qubits: Qubit[]): TrackQubit[] {
    return qubits.map((q, i) => [i, q.value]);
}

function isSame(a: TrackCell | TrackQubit, b: TrackCell | TrackQubit) {
    return JSON.stringify(a) === JSON.stringify(b);
}

/** Returns the cells after the changes. A multi-qubit gate fills all of its cells. */
function applyChanges(
    cells: TrackCell[],
    changes: TrackCell[],
    sizes: Map<string, number>
) {
    const res = [...cells];
    for (const change of changes) {
        const [qubit, time, name] = change;
        const size =
            change.length === 3 && name !== null ? sizes.get(name) ?? 1 : 1;
        for (let i = 0; i < size; i++) {
            const index = res.findIndex(
                (c) => c[0] === qubit + i && c[1] === time
            );
            if (index >= 0) {
                res[index] =
                    i === 0 ? change : [qubit + i, time, name ?? "", qubit];
            }
        }
    }
    return res;
}

/** Changes that turn the cells of `old` to `now` when applied with applyChanges. */
function getChangedCells(
    old: TrackCell[],
    now: TrackCell[],
    sizes: Map<string, number>
): TrackCell[] {
    const changes: TrackCell[] = [];
    let cells = old;
    // The first qubit of a gate comes before the others, so they are already filled.
    now.forEach((cell, i) => {
        if (!isSame(cell, cells[i])) {
            changes.push(cell);
            cells = applyChanges(cells, [cell], sizes);
        }
    });
    return changes;
}

/** Makes the event of a gate action from all cells before and after it. dt is left as 0. */
function describeGateAction(
    action: GateAction,
    old: TrackCell[],
    now: TrackCell[],
    sizes: Map<string, number>
): TrackChange {
    const from = action.type === "add" ? undefined : action.from;
    const to = action.type === "remove" ? undefined : action.to;
    const cell = old.find((c) => c[0] === from?.target && c[1] === from.time);
    const gate = action.type === "add" ? action.gate : cell?.[2] ?? "";
    const size = sizes.get(gate) ?? 1;
    // How far from its first qubit a multi-qubit gate was dragged
    const offset = size > 1 && cell?.length === 4 ? cell[0] - cell[3] : 0;

    const position: number[] = [];
    const changes: TrackCell[] = [];
    if (from) {
        const first = from.target - offset;
        position.push(first, from.time);
        for (let i = 0; i < size; i++) {
            changes.push([first + i, from.time, null]);
        }
    }
    if (to) {
        position.push(to.target - offset, to.time);
        changes.push([to.target - offset, to.time, gate]);
    }
    const others = getChangedCells(
        applyChanges(old, changes, sizes),
        now,
        sizes
    );
    return [
        action.type,
        gate,
        ...position,
        ...(others.length > 0 ? [others] : []),
        0,
    ];
}

function addToDt(ev: TrackEvent, seconds: number) {
    if (Array.isArray(ev)) {
        const i = ev.length - 1;
        ev[i] = roundTenths((ev[i] as number) + seconds);
    } else {
        ev.dt = roundTenths(ev.dt + seconds);
    }
}

export class QuantumTracker {
    private readonly sessionId = Math.random().toString(36).slice(2, 8);
    // Times in tenths of a second: session start (epoch) and elapsed time at the previous event.
    private readonly startTenths = nowTenths();
    private lastElapsedTenths = 0;
    private readonly init: TrackSession["init"];
    // State after the latest recorded action: all cells (also empty ones) and qubits
    private cells: TrackCell[];
    private qubits: TrackQubit[];
    // Sizes of the multi-qubit gates that have been on the board
    private readonly sizes = new Map<string, number>();
    private session?: TrackSession; // this window's session, created on the first event
    private log: TrackSession[];

    /**
     * @param board Board after the saved answer is applied
     * @param qubits Qubits after the saved answer is applied
     * @param savedLog Log in the saved answer
     * @param storagePrefix localStorage key prefix for this user and task; if not given,
     *     unsaved events are not backed up
     */
    constructor(
        board: QuantumBoard,
        qubits: Qubit[],
        savedLog: unknown[],
        private readonly storagePrefix?: string
    ) {
        this.cells = describeBoard(board);
        this.qubits = describeQubits(qubits);
        this.updateSizes(board);
        const empty = this.cells.map((c): TrackCell => [c[0], c[1], null]);
        this.init = {
            cells: getChangedCells(empty, this.cells, this.sizes),
            qubits: this.qubits,
        };
        const saved = savedLog.filter(isTrackSession);
        this.log = mergeTrackSessions(saved, this.loadUnsaved(saved));
    }

    /**
     * Records an action of the user. Must be called after every action that can change the
     * board or the qubits. Actions that didn't change anything (e.g. a gate dropped where
     * it doesn't fit) are not recorded.
     * @param action what the user did
     * @param board board after the action
     * @param qubits qubits after the action
     */
    record(action: TrackAction, board: QuantumBoard, qubits: Qubit[]) {
        const oldCells = this.cells;
        const oldQubits = this.qubits;
        this.cells = describeBoard(board);
        this.qubits = describeQubits(qubits);
        this.updateSizes(board);
        const changedCells = getChangedCells(oldCells, this.cells, this.sizes);
        const changedQubits = this.qubits.filter(
            (q, i) => !isSame(q, oldQubits[i])
        );
        if (changedCells.length === 0 && changedQubits.length === 0) {
            return;
        }
        let ev: TrackEvent;
        if (action.type === "reset") {
            ev = {
                type: "reset",
                dt: 0,
                cells: changedCells,
                qubits: changedQubits,
            };
        } else if (action.type === "toggle") {
            ev = ["toggle", action.qubit, qubits[action.qubit].value, 0];
        } else {
            ev = describeGateAction(action, oldCells, this.cells, this.sizes);
        }
        this.pushEvent(ev);
    }

    /**
     * Adds a save marker and returns the log to send with the answer. The marker is added
     * before sending, so that the saved answer contains its own marker.
     * `finishSave` must be called when the save is done.
     */
    startSave(): TrackedSave {
        const marker: TrackSaveEvent = {type: "save", dt: 0};
        this.pushEvent(marker);
        // Deep copy, so that later events don't change what was sent.
        const log = JSON.parse(JSON.stringify(this.log)) as TrackSession[];
        return {log, marker};
    }

    /**
     * @param save the save that is done
     * @param stored whether a new answer was stored. If not (the save failed or the circuit
     *     was the same as in the newest answer), the events stay waiting for the next answer.
     */
    finishSave(save: TrackedSave, stored: boolean) {
        if (stored) {
            this.clearSaved(save.log);
        } else {
            this.removeMarker(save.marker);
        }
    }

    /**
     * Adds an event to this window's session and sets its dt, which must be 0.
     * dt is computed from rounded elapsed time, so t + sum(dt) is exact (no rounding drift).
     */
    private pushEvent(ev: TrackEvent) {
        const elapsed = nowTenths() - this.startTenths;
        addToDt(ev, (elapsed - this.lastElapsedTenths) / 10);
        this.lastElapsedTenths = elapsed;
        if (!this.session) {
            this.session = {
                id: this.sessionId,
                t: this.startTenths / 10,
                init: this.init,
                e: [],
            };
            this.log.push(this.session);
        }
        if (this.sizes.size > 0) {
            this.session.sizes = Object.fromEntries(this.sizes);
        }
        this.session.e.push(ev);
        console.log("Session events:\n", this.session.e);
        this.storeSession();
    }

    private updateSizes(board: QuantumBoard) {
        for (const cell of board.board.flat()) {
            if (cell instanceof MultiQubitGate) {
                this.sizes.set(cell.name, cell.size);
            }
        }
    }

    /** Removes a save marker. Its dt is added to the next event so that times stay exact. */
    private removeMarker(marker: TrackSaveEvent) {
        const events = this.session?.e ?? [];
        const i = events.indexOf(marker);
        if (i < 0) {
            return;
        }
        events.splice(i, 1);
        if (i < events.length) {
            addToDt(events[i], marker.dt);
        } else {
            this.lastElapsedTenths -= Math.round(marker.dt * 10);
        }
        if (events.length === 0) {
            // Drop the session too, so that an empty one isn't saved with a later answer.
            this.log = this.log.filter((s) => s !== this.session);
            this.session = undefined;
        }
        this.storeSession();
    }

    // ---- localStorage backup ---------------------------------------------

    /** Loads sessions of this user and task that are not (fully) in the saved log. */
    private loadUnsaved(saved: TrackSession[]): TrackSession[] {
        const prefix = this.storagePrefix;
        const unsaved: TrackSession[] = [];
        if (!prefix) {
            return unsaved;
        }
        try {
            // The rest of the key is a session id, which has no "_". This skips keys of tasks
            // whose name only starts with this task's name (e.g. "task_2" when this is "task").
            const keys = Object.keys(window.localStorage).filter(
                (k) =>
                    k.startsWith(prefix) &&
                    !k.slice(prefix.length).includes("_")
            );
            for (const key of keys) {
                const s = getStorage(key);
                if (
                    !isTrackSession(s) ||
                    saved.some(
                        (o) => o.id === s.id && eventCount(o) >= eventCount(s)
                    )
                ) {
                    window.localStorage.removeItem(key);
                } else {
                    unsaved.push(s);
                }
            }
        } catch (e) {
            // localStorage unavailable; continue with the saved log only.
        }
        return unsaved;
    }

    /** Backs up this window's session, or removes the backup if there is no session. */
    private storeSession() {
        if (!this.storagePrefix) {
            return;
        }
        const key = this.storagePrefix + this.sessionId;
        try {
            if (this.session) {
                setStorage(key, this.session);
            } else {
                window.localStorage.removeItem(key);
            }
        } catch (e) {
            // Storage unavailable or full; tracking still works in memory.
        }
    }

    /** Removes backups of sessions that were saved in full. */
    private clearSaved(sent: TrackSession[]) {
        if (!this.storagePrefix) {
            return;
        }
        try {
            for (const s of sent) {
                const key = this.storagePrefix + s.id;
                const stored = getStorage(key);
                if (
                    isTrackSession(stored) &&
                    eventCount(stored) <= eventCount(s)
                ) {
                    window.localStorage.removeItem(key);
                }
            }
        } catch (e) {
            // ignore
        }
    }
}
