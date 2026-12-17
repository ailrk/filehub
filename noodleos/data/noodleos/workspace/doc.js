/*
 * Workspace document: the synchronised part of the desktop workspace, as plain data.
 *
 * Pure: no DOM, storage or network, and no imports. The view renders a doc;
 * sync moves docs between tabs, the server and devices. Every incoming doc goes
 * through `mergeDocs`, and every local change goes through `create`, `update`
 * or `remove`. Tested in test/doc.test.ts.
 *
 * ---------------------------------------------------------------------------
 * Model (a state-based CRDT)
 *
 *   doc      = tables: workspaces, windows, hLinks, cables, windowState, toolIcons,
 *              boxes, textRuns, textDeletes (shared texts, see text.ts)
 *   table    = entries keyed by id
 *   entry    = registers: `alive`, plus one per field group
 *   register = { value, stamp }
 *
 * Merging two registers keeps the one with the larger stamp (ties, which a
 * correct clock never produces, are broken by comparing the values with
 * compareJson). Entries, tables and docs merge key by key.
 *
 * The server merges docs too (noodleos/core/NoodleOS/WorkspaceDoc.hs). Both
 * must pick the same winner for every pair of registers, or a tab and the
 * server could push their own winner back and forth forever; that's why the
 * tie-break is compareJson, which is simple to port exactly. Shared fixtures
 * (test/fixtures) check that the two agree.
 *
 * Why replicas converge: picking the larger of two values under a total order
 * is commutative, associative and idempotent, and merging key by key keeps all
 * three properties. So replicas that have received the same docs, in any order,
 * any number of times, hold equal docs.
 *
 * Deletion: `alive` is a register like any other. Removing an entry sets it to
 * false (a tombstone; the fields are kept). A later edit sets it back to true.
 * Whatever happened last wins, with no special cases.
 *
 * Time: stamps come from a hybrid logical clock (wall time in ms, a counter,
 * and the replica id). A replica's next stamp is always greater than any stamp
 * it has seen, so an edit made after receiving a doc beats everything in it,
 * even when device clocks disagree.
 *
 * Every edit is a merge with a doc holding just the new registers, so applying
 * an edit and receiving the resulting doc are the same thing.
 * ---------------------------------------------------------------------------
 */
/** The smallest stamp. Anything written with it loses to any real edit. */
export const GENESIS = { wall: 0, counter: 0, replica: '' };
/** By wall time, then counter, then replica id (UTF-16 code units, JavaScript's `<`). */
export function compareStamps(a, b) {
    if (a.wall !== b.wall)
        return a.wall < b.wall ? -1 : 1;
    if (a.counter !== b.counter)
        return a.counter < b.counter ? -1 : 1;
    if (a.replica !== b.replica)
        return a.replica < b.replica ? -1 : 1;
    return 0;
}
export function newClock(replica) {
    return { replica, wall: 0, counter: 0 };
}
/** Issue a stamp at local time `now`, greater than everything seen so far. */
export function tick(clock, now) {
    const wall = Math.max(now, clock.wall);
    const counter = wall === clock.wall ? clock.counter + 1 : 0;
    const next = { replica: clock.replica, wall, counter };
    return { clock: next, stamp: next };
}
/** Advance the clock past every stamp in `doc`. Call after receiving a doc. */
export function observe(clock, doc) {
    let { wall, counter } = clock;
    forEachRegister(doc, reg => {
        const s = reg.stamp;
        if (s.wall > wall || (s.wall === wall && s.counter > counter)) {
            wall = s.wall;
            counter = s.counter;
        }
    });
    return { replica: clock.replica, wall, counter };
}
export const TABLE_NAMES = ['workspaces', 'windows', 'hLinks', 'cables', 'windowState', 'toolIcons', 'boxes', 'textRuns', 'textDeletes'];
export const DOC_VERSION = 2;
/**
 * Every doc starts with the default workspace, written at GENESIS. Two fresh
 * devices therefore create the very same entry and merge to one workspace, and
 * any real edit (e.g. a rename) beats it.
 */
export const DEFAULT_WORKSPACE_ID = 'default';
export const DEFAULT_WORKSPACE_NAME = 'Workspace 1';
export function emptyDoc() {
    const doc = {
        version: DOC_VERSION,
        workspaces: {}, windows: {}, hLinks: {}, cables: {}, windowState: {}, toolIcons: {}, boxes: {}, textRuns: {}, textDeletes: {},
    };
    return create(doc, 'workspaces', DEFAULT_WORKSPACE_ID, { name: DEFAULT_WORKSPACE_NAME }, GENESIS);
}
function mergeRegisters(a, b) {
    // Malformed registers (bugs, hand-made data): still pick deterministically.
    if (!isStamp(a?.stamp) || !isStamp(b?.stamp))
        return compareJson(a, b) >= 0 ? a : b;
    const byStamp = compareStamps(a.stamp, b.stamp);
    if (byStamp !== 0)
        return byStamp > 0 ? a : b;
    // Same stamp: only possible with a broken clock or hand-made data. Still pick
    // deterministically, so merge stays commutative.
    return compareJson(a.value, b.value) >= 0 ? a : b;
}
function isStamp(s) {
    const st = s;
    return !!st && typeof st === 'object' &&
        typeof st.wall === 'number' && typeof st.counter === 'number' && typeof st.replica === 'string';
}
/**
 * A total order on JSON values, defined so that it can be ported exactly
 * (the server's copy is in NoodleOS/WorkspaceDoc.hs):
 *   null < false < true < numbers < strings < arrays < objects
 *   numbers by value; strings by UTF-16 code units (JavaScript's `<`);
 *   arrays element by element, then by length;
 *   objects by their sorted keys (as arrays of strings), then by the values
 *   in key order. A missing value (undefined) counts as null.
 */
export function compareJson(a, b) {
    const ra = jsonRank(a), rb = jsonRank(b);
    if (ra !== rb)
        return ra < rb ? -1 : 1;
    switch (ra) {
        case 3: return cmp(a, b);
        case 4: return cmp(a, b);
        case 5: return compareArrays(a, b, compareJson);
        case 6: {
            const oa = a, ob = b;
            const ka = Object.keys(oa).sort(), kb = Object.keys(ob).sort();
            const byKeys = compareArrays(ka, kb, (x, y) => cmp(x, y));
            if (byKeys !== 0)
                return byKeys;
            for (const k of ka) {
                const c = compareJson(oa[k], ob[k]);
                if (c !== 0)
                    return c;
            }
            return 0;
        }
        default: return 0; // null, false, true
    }
}
function jsonRank(v) {
    if (v === null || v === undefined)
        return 0;
    if (v === false)
        return 1;
    if (v === true)
        return 2;
    if (typeof v === 'number')
        return 3;
    if (typeof v === 'string')
        return 4;
    if (Array.isArray(v))
        return 5;
    return 6;
}
function cmp(a, b) {
    return a < b ? -1 : a > b ? 1 : 0;
}
function compareArrays(a, b, compare) {
    for (let i = 0; i < Math.min(a.length, b.length); i++) {
        const c = compare(a[i], b[i]);
        if (c !== 0)
            return c;
    }
    return cmp(a.length, b.length);
}
/** Merge two records key by key; keys present on one side only are kept. */
function mergeByKey(a, b, mergeValue) {
    const out = { ...a };
    for (const [key, value] of Object.entries(b)) {
        out[key] = key in out ? mergeValue(out[key], value) : value;
    }
    return out;
}
const mergeEntries = (a, b) => mergeByKey(a, b, mergeRegisters);
const mergeTables = (a, b) => mergeByKey(a, b, mergeEntries);
/**
 * Every table either doc has, like the server: a doc from before a table
 * existed still merges, and a tab never drops a table it doesn't know yet.
 */
export function mergeDocs(a, b) {
    const { version: _va, ...tablesA } = a;
    const { version: _vb, ...tablesB } = b;
    return { ...mergeByKey(tablesA, tablesB, mergeTables), version: DOC_VERSION };
}
/** Same content, regardless of key order. */
export function sameDoc(a, b) {
    return canonicalJson(a) === canonicalJson(b);
}
// ---------------------------------------------------------------------------
// Edits. Each returns a new doc and never lowers a register (see header).
// ---------------------------------------------------------------------------
/** Write `entry` into the doc by merging, so an older stamp can never win. */
function writeEntry(doc, table, id, entry) {
    const current = doc[table];
    const merged = id in current ? mergeEntries(current[id], entry) : entry;
    return { ...doc, [table]: { ...current, [id]: merged } };
}
const reg = (value, stamp) => ({ value, stamp });
/** Create (or overwrite) an entry with all its fields. */
export function create(doc, table, id, fields, stamp) {
    const entry = { alive: reg(true, stamp) };
    for (const [field, value] of Object.entries(fields))
        entry[field] = reg(value, stamp);
    return writeEntry(doc, table, id, entry);
}
/** Set one field group. Also marks the entry alive: editing brings a deleted entry back. */
export function update(doc, table, id, field, value, stamp) {
    if (!(id in doc[table]))
        return doc; // can't edit what we've never seen
    return writeEntry(doc, table, id, { alive: reg(true, stamp), [field]: reg(value, stamp) });
}
/** Delete an entry, leaving a tombstone. */
export function remove(doc, table, id, stamp) {
    if (!(id in doc[table]))
        return doc;
    return writeEntry(doc, table, id, { alive: reg(false, stamp) });
}
/**
 * Delete a workspace and everything on it: its windows (with their cables,
 * saved state and shared texts), its Home links, tool icon places and boxes.
 * Tombstones, like any delete. An edit made at the same time elsewhere
 * revives the entry it edits (see update), but a window whose workspace is
 * gone is never shown (visibleWindows), so the workspace stays deleted.
 */
export function removeWorkspace(doc, workspaceId, stamp) {
    const windowIds = new Set(live(doc, 'windows').filter(w => w.meta.workspaceId === workspaceId).map(w => w.id));
    const doomed = [
        ['workspaces', workspaceId],
        ...[...windowIds].map(id => ['windows', id]),
        ...live(doc, 'cables').filter(c => windowIds.has(c.ends.fromWindowId) || windowIds.has(c.ends.toWindowId))
            .map(c => ['cables', c.id]),
        ...live(doc, 'windowState').filter(s => windowIds.has(s.owner.windowId)).map(s => ['windowState', s.id]),
        ...live(doc, 'textRuns').filter(t => windowIds.has(t.owner.windowId)).map(t => ['textRuns', t.id]),
        ...live(doc, 'textDeletes').filter(t => windowIds.has(t.owner.windowId)).map(t => ['textDeletes', t.id]),
        ...live(doc, 'hLinks').filter(h => h.target.workspaceId === workspaceId).map(h => ['hLinks', h.id]),
        ...live(doc, 'toolIcons').filter(t => t.owner.workspaceId === workspaceId).map(t => ['toolIcons', t.id]),
        ...live(doc, 'boxes').filter(b => b.home.workspaceId === workspaceId).map(b => ['boxes', b.id]),
    ];
    return doomed.reduce((d, [table, id]) => remove(d, table, id, stamp), doc);
}
/** One id per connection, so two replicas making the same connection create one cable. */
export function cableId(ends) {
    return `${ends.fromWindowId}|${ends.toWindowId}|${ends.toPortName}`;
}
/**
 * Where the viewer keeps its location ({ path, mime, targetId }), as one value
 * because the three must change together. Named here because older formats
 * kept it in a per-window field that migration moves into windowState.
 */
export const VIEWER_PLUGIN = '__viewer__';
export const VIEWER_LOCATION_KEY = 'location';
export function windowStateId(windowId, key) {
    return `${windowId}/${key}`;
}
/** Set one key of a window's plugin state. */
export function setWindowState(doc, windowId, key, value, stamp) {
    return create(doc, 'windowState', windowStateId(windowId, key), { owner: { windowId, key }, value }, stamp);
}
/** One key of a window's plugin state, or undefined if never set. */
export function getWindowState(doc, windowId, key) {
    return get(doc, 'windowState', windowStateId(windowId, key))?.value;
}
export function toolIconId(workspaceId, tool) {
    return `${workspaceId}/${tool}`;
}
/** Move a desktop tool's icon on a workspace's home desktop. */
export function placeToolIcon(doc, workspaceId, tool, position, stamp) {
    return create(doc, 'toolIcons', toolIconId(workspaceId, tool), { owner: { workspaceId, tool }, position }, stamp);
}
/**
 * Put a tool's icon in a Home box, or (null) back on the desktop. An icon
 * nobody moved has no entry yet: then one is made, standing at `position`.
 */
export function boxToolIcon(doc, workspaceId, tool, position, box, stamp) {
    const id = toolIconId(workspaceId, tool);
    return id in doc.toolIcons
        ? update(doc, 'toolIcons', id, 'box', box, stamp)
        : create(doc, 'toolIcons', id, { owner: { workspaceId, tool }, position, box }, stamp);
}
/** Drop tombstones older than `maxAgeMs`. A replica offline longer than that may bring them back. */
export function pruneTombstones(doc, now, maxAgeMs) {
    const out = {};
    for (const name of TABLE_NAMES) {
        const kept = {};
        for (const [id, entry] of Object.entries(doc[name])) {
            const alive = entry.alive;
            if (alive && alive.value === false && alive.stamp.wall < now - maxAgeMs)
                continue;
            kept[id] = entry;
        }
        out[name] = kept;
    }
    return { version: DOC_VERSION, ...out };
}
/** The current values of one entry, or null if it is deleted or unknown. */
export function get(doc, table, id) {
    const entry = doc[table][id];
    if (!entry || entry.alive?.value !== true)
        return null;
    const out = { id };
    for (const [field, register] of Object.entries(entry)) {
        if (field !== 'alive')
            out[field] = register.value;
    }
    return out;
}
/** All live entries of a table, sorted by id so every replica lists them in the same order. */
export function live(doc, table) {
    return Object.keys(doc[table]).sort()
        .map(id => get(doc, table, id))
        .filter((x) => x !== null);
}
/** Windows to show: live, in a live workspace. */
export function visibleWindows(doc) {
    return live(doc, 'windows').filter(w => get(doc, 'workspaces', w.meta.workspaceId) !== null);
}
/**
 * Cables to draw: live, with both windows shown. Closing a window doesn't delete
 * its cables; they're hidden, and come back if the window does.
 */
export function visibleCables(doc) {
    const shown = new Set(visibleWindows(doc).map(w => w.id));
    return live(doc, 'cables').filter(c => shown.has(c.ends.fromWindowId) && shown.has(c.ends.toWindowId));
}
/**
 * Convert a v1 doc. v1 timestamps become stamps from replica 'v1'.
 *
 * v1 created its first workspace with updatedAt 0 and never changed it, so
 * every device had its own "Workspace 1" (the duplicate-workspace bug). Those
 * all become the shared default workspace, together with their windows and links.
 */
export function fromV1(v1) {
    const stampOf = (updatedAt) => ({ wall: updatedAt ?? 0, counter: 0, replica: 'v1' });
    const wsId = (ws) => (ws.updatedAt ?? 0) === 0 ? DEFAULT_WORKSPACE_ID : ws.id;
    const renamed = new Map(v1.workspaces.map(ws => [ws.id, wsId(ws)]));
    const toWsId = (id) => renamed.get(id) ?? id;
    let doc = emptyDoc();
    for (const ws of v1.workspaces) {
        if (wsId(ws) !== DEFAULT_WORKSPACE_ID)
            doc = create(doc, 'workspaces', ws.id, { name: ws.name }, stampOf(ws.updatedAt));
        for (const { id, label, x, y, updatedAt, ...target } of ws.hLinks) {
            doc = create(doc, 'hLinks', id, {
                target: { ...target, workspaceId: toWsId(ws.id) },
                position: { x, y },
                label,
            }, stampOf(updatedAt));
        }
    }
    for (const w of v1.windows) {
        doc = create(doc, 'windows', w.id, {
            meta: { pluginName: w.pluginName, title: w.title, workspaceId: toWsId(w.workspaceId) },
            geometry: { x: w.x, y: w.y, width: w.width, height: w.height },
            minimized: w.minimized,
        }, stampOf(w.updatedAt));
        // Only the viewer used v1's pluginState: it was the viewer's location.
        if (w.pluginName === VIEWER_PLUGIN && w.pluginState != null) {
            doc = setWindowState(doc, w.id, VIEWER_LOCATION_KEY, w.pluginState, stampOf(w.updatedAt));
        }
    }
    for (const { updatedAt, ...ends } of v1.cables) {
        doc = create(doc, 'cables', cableId(ends), { ends }, stampOf(updatedAt));
    }
    return doc;
}
// ---------------------------------------------------------------------------
// Parsing docs that come from storage or the network
// ---------------------------------------------------------------------------
/**
 * A doc from storage or the network: v2 as is, v1 migrated, anything else null.
 * Only the outer shape is checked; registers are trusted (they come from our
 * own code, and merge copes with odd values).
 */
export function parseDoc(raw) {
    if (!raw || typeof raw !== 'object')
        return null;
    const r = raw;
    if (r.version === 1) {
        const v1 = raw;
        return Array.isArray(v1.workspaces) && Array.isArray(v1.windows) && Array.isArray(v1.cables) ? fromV1(v1) : null;
    }
    if (r.version !== DOC_VERSION)
        return null;
    const doc = raw;
    const isTable = (t) => !!t && typeof t === 'object' && !Array.isArray(t);
    // Tables added later (e.g. windowState) are missing from older v2 docs: start them empty.
    const out = { version: DOC_VERSION };
    for (const name of TABLE_NAMES) {
        if (doc[name] === undefined)
            out[name] = {};
        else if (isTable(doc[name]))
            out[name] = doc[name];
        else
            return null;
    }
    return movePluginStateField(out);
}
/**
 * The first v2 docs kept the viewer's location in a `pluginState` register of
 * the window. Move it to windowState, keeping its stamp, so every replica makes
 * the same change and a newer location set since still wins.
 */
function movePluginStateField(doc) {
    let out = doc;
    for (const [id, entry] of Object.entries(doc.windows)) {
        const legacy = entry.pluginState;
        if (!legacy)
            continue;
        const { pluginState: _, ...rest } = entry;
        out = { ...out, windows: { ...out.windows, [id]: rest } };
        const plugin = entry.meta?.value?.pluginName;
        if (plugin === VIEWER_PLUGIN && legacy.value != null) {
            out = setWindowState(out, id, VIEWER_LOCATION_KEY, legacy.value, legacy.stamp);
        }
    }
    return out;
}
// ---------------------------------------------------------------------------
// Helpers
// ---------------------------------------------------------------------------
function forEachRegister(doc, f) {
    for (const name of TABLE_NAMES) {
        for (const entry of Object.values(doc[name])) {
            for (const register of Object.values(entry))
                f(register);
        }
    }
}
/** JSON with object keys sorted, so equal values always serialise the same way. */
export function canonicalJson(value) {
    return JSON.stringify(value, (_key, v) => v && typeof v === 'object' && !Array.isArray(v)
        ? Object.fromEntries(Object.keys(v).sort().map(k => [k, v[k]]))
        : v) ?? 'undefined';
}
