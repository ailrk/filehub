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

// ---------------------------------------------------------------------------
// Stamps and the clock
// ---------------------------------------------------------------------------

export interface Stamp {
  readonly wall: number;     // ms since epoch, or a logical time
  readonly counter: number;  // orders stamps with the same wall time
  readonly replica: string;  // breaks ties between replicas
}

/** The smallest stamp. Anything written with it loses to any real edit. */
export const GENESIS: Stamp = { wall: 0, counter: 0, replica: '' };

/** By wall time, then counter, then replica id (UTF-16 code units, JavaScript's `<`). */
export function compareStamps(a: Stamp, b: Stamp): number {
  if (a.wall !== b.wall) return a.wall < b.wall ? -1 : 1;
  if (a.counter !== b.counter) return a.counter < b.counter ? -1 : 1;
  if (a.replica !== b.replica) return a.replica < b.replica ? -1 : 1;
  return 0;
}

/** A replica's clock: the largest (wall, counter) it has issued or seen. */
export interface Clock {
  readonly replica: string;
  readonly wall: number;
  readonly counter: number;
}

export function newClock(replica: string): Clock {
  return { replica, wall: 0, counter: 0 };
}

/** Issue a stamp at local time `now`, greater than everything seen so far. */
export function tick(clock: Clock, now: number): { clock: Clock; stamp: Stamp } {
  const wall = Math.max(now, clock.wall);
  const counter = wall === clock.wall ? clock.counter + 1 : 0;
  const next = { replica: clock.replica, wall, counter };
  return { clock: next, stamp: next };
}

/** Advance the clock past every stamp in `doc`. Call after receiving a doc. */
export function observe(clock: Clock, doc: WorkspaceDoc): Clock {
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

// ---------------------------------------------------------------------------
// Registers, entries, tables
// ---------------------------------------------------------------------------

export interface Register<T> {
  readonly value: T;
  readonly stamp: Stamp;
}

/** An entry: `alive` plus one register per field group of F. */
export type Entry<F> =
  { readonly alive: Register<boolean> } &
  { readonly [K in keyof F]: Register<F[K]> };

export type Table<F> = { readonly [id: string]: Entry<F> };

// ---------------------------------------------------------------------------
// The document
// ---------------------------------------------------------------------------

export interface WorkspaceFields {
  name: string;
}

/**
 * A window. Field groups that change independently get their own register.
 * A plugin's own state lives in the windowState table, not here.
 */
export interface WindowFields {
  meta: { pluginName: string; title: string; workspaceId: string };
  geometry: { x: number; y: number; width: number; height: number };
  minimized: boolean;
}

/** A file shortcut ("home link") placed on a workspace's home desktop. */
export interface HLinkFields {
  target: {
    workspaceId: string;
    targetId: string;
    path: string;
    clientPath: string;
    mime: string;
    /** The file type it was pinned with, the file table's data-ftype ('dir', 'image', …). Older docs: a boxicons class. */
    icon: string;
    mtime: string;
    atime: string;
    size: string;
  };
  position: { x: number; y: number };
  label: string | null;
  /** The Home box it's in (see BoxFields), if any. Missing in docs from before boxes. */
  box?: string | null;
}

export interface CableEnds {
  fromWindowId: string;
  toWindowId: string;
  toPortName: string;
}

/** A cable's id is derived from its ends (see cableId), so the ends never change. */
export interface CableFields {
  ends: CableEnds;
}

/**
 * One value of a plugin's synced state, owned by a window (see the plugin API
 * in hdesktop/pluginUI.ts). Its id is derived from the owner (windowStateId),
 * so the owner never changes and every key merges on its own: two tabs setting
 * different keys at once both win.
 */
export interface WindowStateFields {
  owner: { windowId: string; key: string };
  value: unknown;
}

/**
 * Where a desktop tool's icon sits on a workspace's home desktop. The tools
 * themselves come from the plugin config; only a moved icon has an entry.
 * Its id is derived from the owner (toolIconId), so the owner never changes.
 */
export interface ToolIconFields {
  owner: { workspaceId: string; tool: string };
  position: { x: number; y: number };
  /** The Home box it's in, if any (as for a home link). */
  box?: string | null;
}

/**
 * A box on a workspace's home desktop: an icon that holds other icons (home
 * links and tools), to keep them together. What's in it is said by the
 * members (their `box`), so two people adding to a box at once both succeed.
 * A member of a box that's gone is simply on the desktop again.
 */
export interface BoxFields {
  home: { workspaceId: string };
  name: string;
  position: { x: number; y: number };
}

/** A shared text: one key of a window's plugin state (see workspace/text.ts). */
export interface TextOwner {
  windowId: string;
  key: string;
}

/** A character of a shared text: position `offset` in run `run`. */
export interface CharId {
  run: string;
  offset: number;
}

/**
 * Text inserted in one go (workspace/text.ts). Its first character hangs off
 * `origin`; each later character follows the one before it. Only the replica
 * that made the run extends `text`, and only by appending.
 */
export interface TextRunFields {
  owner: TextOwner;
  origin: { parent: CharId | null; side: 'left' | 'right' };
  text: string;
}

/** Characters deleted by one edit, as [from, to) offsets of runs. Never undone. */
export interface TextDeleteFields {
  owner: TextOwner;
  ranges: { run: string; from: number; to: number }[];
}

export interface Tables {
  workspaces: WorkspaceFields;
  windows: WindowFields;
  hLinks: HLinkFields;
  cables: CableFields;
  windowState: WindowStateFields;
  toolIcons: ToolIconFields;
  boxes: BoxFields;
  textRuns: TextRunFields;
  textDeletes: TextDeleteFields;
}

export type TableName = keyof Tables;

export const TABLE_NAMES: readonly TableName[] = ['workspaces', 'windows', 'hLinks', 'cables', 'windowState', 'toolIcons', 'boxes', 'textRuns', 'textDeletes'];

export const DOC_VERSION = 2;

export type WorkspaceDoc =
  { readonly version: typeof DOC_VERSION } &
  { readonly [N in TableName]: Table<Tables[N]> };

/**
 * Every doc starts with the default workspace, written at GENESIS. Two fresh
 * devices therefore create the very same entry and merge to one workspace, and
 * any real edit (e.g. a rename) beats it.
 */
export const DEFAULT_WORKSPACE_ID = 'default';
export const DEFAULT_WORKSPACE_NAME = 'Workspace 1';

export function emptyDoc(): WorkspaceDoc {
  const doc: WorkspaceDoc = {
    version: DOC_VERSION,
    workspaces: {}, windows: {}, hLinks: {}, cables: {}, windowState: {}, toolIcons: {}, boxes: {}, textRuns: {}, textDeletes: {},
  };
  return create(doc, 'workspaces', DEFAULT_WORKSPACE_ID, { name: DEFAULT_WORKSPACE_NAME }, GENESIS);
}

// ---------------------------------------------------------------------------
// Merge
// ---------------------------------------------------------------------------

type AnyEntry = { readonly [field: string]: Register<unknown> };
type AnyTable = { readonly [id: string]: AnyEntry };

function mergeRegisters<T>(a: Register<T>, b: Register<T>): Register<T> {
  // Malformed registers (bugs, hand-made data): still pick deterministically.
  if (!isStamp(a?.stamp) || !isStamp(b?.stamp)) return compareJson(a, b) >= 0 ? a : b;
  const byStamp = compareStamps(a.stamp, b.stamp);
  if (byStamp !== 0) return byStamp > 0 ? a : b;
  // Same stamp: only possible with a broken clock or hand-made data. Still pick
  // deterministically, so merge stays commutative.
  return compareJson(a.value, b.value) >= 0 ? a : b;
}

function isStamp(s: unknown): s is Stamp {
  const st = s as Stamp;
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
export function compareJson(a: unknown, b: unknown): number {
  const ra = jsonRank(a), rb = jsonRank(b);
  if (ra !== rb) return ra < rb ? -1 : 1;
  switch (ra) {
    case 3: return cmp(a as number, b as number);
    case 4: return cmp(a as string, b as string);
    case 5: return compareArrays(a as unknown[], b as unknown[], compareJson);
    case 6: {
      const oa = a as Record<string, unknown>, ob = b as Record<string, unknown>;
      const ka = Object.keys(oa).sort(), kb = Object.keys(ob).sort();
      const byKeys = compareArrays(ka, kb, (x, y) => cmp(x as string, y as string));
      if (byKeys !== 0) return byKeys;
      for (const k of ka) {
        const c = compareJson(oa[k], ob[k]);
        if (c !== 0) return c;
      }
      return 0;
    }
    default: return 0;  // null, false, true
  }
}

function jsonRank(v: unknown): number {
  if (v === null || v === undefined) return 0;
  if (v === false) return 1;
  if (v === true) return 2;
  if (typeof v === 'number') return 3;
  if (typeof v === 'string') return 4;
  if (Array.isArray(v)) return 5;
  return 6;
}

function cmp<T extends number | string>(a: T, b: T): number {
  return a < b ? -1 : a > b ? 1 : 0;
}

function compareArrays(a: unknown[], b: unknown[], compare: (x: unknown, y: unknown) => number): number {
  for (let i = 0; i < Math.min(a.length, b.length); i++) {
    const c = compare(a[i], b[i]);
    if (c !== 0) return c;
  }
  return cmp(a.length, b.length);
}

/** Merge two records key by key; keys present on one side only are kept. */
function mergeByKey<V>(a: { readonly [k: string]: V }, b: { readonly [k: string]: V }, mergeValue: (x: V, y: V) => V) {
  const out: { [k: string]: V } = { ...a };
  for (const [key, value] of Object.entries(b)) {
    out[key] = key in out ? mergeValue(out[key], value) : value;
  }
  return out;
}

const mergeEntries = (a: AnyEntry, b: AnyEntry): AnyEntry => mergeByKey(a, b, mergeRegisters);
const mergeTables = (a: AnyTable, b: AnyTable): AnyTable => mergeByKey(a, b, mergeEntries);

/**
 * Every table either doc has, like the server: a doc from before a table
 * existed still merges, and a tab never drops a table it doesn't know yet.
 */
export function mergeDocs(a: WorkspaceDoc, b: WorkspaceDoc): WorkspaceDoc {
  const { version: _va, ...tablesA } = a as unknown as Record<string, AnyTable>;
  const { version: _vb, ...tablesB } = b as unknown as Record<string, AnyTable>;
  return { ...mergeByKey(tablesA, tablesB, mergeTables), version: DOC_VERSION } as unknown as WorkspaceDoc;
}

/** Same content, regardless of key order. */
export function sameDoc(a: WorkspaceDoc, b: WorkspaceDoc): boolean {
  return canonicalJson(a) === canonicalJson(b);
}

// ---------------------------------------------------------------------------
// Edits. Each returns a new doc and never lowers a register (see header).
// ---------------------------------------------------------------------------

/** Write `entry` into the doc by merging, so an older stamp can never win. */
function writeEntry(doc: WorkspaceDoc, table: TableName, id: string, entry: AnyEntry): WorkspaceDoc {
  const current = doc[table] as AnyTable;
  const merged = id in current ? mergeEntries(current[id], entry) : entry;
  return { ...doc, [table]: { ...current, [id]: merged } };
}

const reg = <T>(value: T, stamp: Stamp): Register<T> => ({ value, stamp });

/** Create (or overwrite) an entry with all its fields. */
export function create<N extends TableName>(
  doc: WorkspaceDoc, table: N, id: string, fields: Tables[N], stamp: Stamp,
): WorkspaceDoc {
  const entry: { [field: string]: Register<unknown> } = { alive: reg(true, stamp) };
  for (const [field, value] of Object.entries(fields)) entry[field] = reg(value, stamp);
  return writeEntry(doc, table, id, entry);
}

/** Set one field group. Also marks the entry alive: editing brings a deleted entry back. */
export function update<N extends TableName, K extends keyof Tables[N] & string>(
  doc: WorkspaceDoc, table: N, id: string, field: K, value: Tables[N][K], stamp: Stamp,
): WorkspaceDoc {
  if (!(id in doc[table])) return doc;  // can't edit what we've never seen
  return writeEntry(doc, table, id, { alive: reg(true, stamp), [field]: reg(value, stamp) });
}

/** Delete an entry, leaving a tombstone. */
export function remove(doc: WorkspaceDoc, table: TableName, id: string, stamp: Stamp): WorkspaceDoc {
  if (!(id in doc[table])) return doc;
  return writeEntry(doc, table, id, { alive: reg(false, stamp) });
}

/**
 * Delete a workspace and everything on it: its windows (with their cables,
 * saved state and shared texts), its Home links, tool icon places and boxes.
 * Tombstones, like any delete. An edit made at the same time elsewhere
 * revives the entry it edits (see update), but a window whose workspace is
 * gone is never shown (visibleWindows), so the workspace stays deleted.
 */
export function removeWorkspace(doc: WorkspaceDoc, workspaceId: string, stamp: Stamp): WorkspaceDoc {
  const windowIds = new Set(live(doc, 'windows').filter(w => w.meta.workspaceId === workspaceId).map(w => w.id));
  const doomed: [TableName, string][] = [
    ['workspaces', workspaceId],
    ...[...windowIds].map(id => ['windows', id] as [TableName, string]),
    ...live(doc, 'cables').filter(c => windowIds.has(c.ends.fromWindowId) || windowIds.has(c.ends.toWindowId))
      .map(c => ['cables', c.id] as [TableName, string]),
    ...live(doc, 'windowState').filter(s => windowIds.has(s.owner.windowId)).map(s => ['windowState', s.id] as [TableName, string]),
    ...live(doc, 'textRuns').filter(t => windowIds.has(t.owner.windowId)).map(t => ['textRuns', t.id] as [TableName, string]),
    ...live(doc, 'textDeletes').filter(t => windowIds.has(t.owner.windowId)).map(t => ['textDeletes', t.id] as [TableName, string]),
    ...live(doc, 'hLinks').filter(h => h.target.workspaceId === workspaceId).map(h => ['hLinks', h.id] as [TableName, string]),
    ...live(doc, 'toolIcons').filter(t => t.owner.workspaceId === workspaceId).map(t => ['toolIcons', t.id] as [TableName, string]),
    ...live(doc, 'boxes').filter(b => b.home.workspaceId === workspaceId).map(b => ['boxes', b.id] as [TableName, string]),
  ];
  return doomed.reduce((d, [table, id]) => remove(d, table, id, stamp), doc);
}

/** One id per connection, so two replicas making the same connection create one cable. */
export function cableId(ends: CableEnds): string {
  return `${ends.fromWindowId}|${ends.toWindowId}|${ends.toPortName}`;
}

/**
 * Where the viewer keeps its location ({ path, mime, targetId }), as one value
 * because the three must change together. Named here because older formats
 * kept it in a per-window field that migration moves into windowState.
 */
export const VIEWER_PLUGIN = '__viewer__';
export const VIEWER_LOCATION_KEY = 'location';

export function windowStateId(windowId: string, key: string): string {
  return `${windowId}/${key}`;
}

/** Set one key of a window's plugin state. */
export function setWindowState(doc: WorkspaceDoc, windowId: string, key: string, value: unknown, stamp: Stamp): WorkspaceDoc {
  return create(doc, 'windowState', windowStateId(windowId, key), { owner: { windowId, key }, value }, stamp);
}

/** One key of a window's plugin state, or undefined if never set. */
export function getWindowState(doc: WorkspaceDoc, windowId: string, key: string): unknown {
  return get(doc, 'windowState', windowStateId(windowId, key))?.value;
}

export function toolIconId(workspaceId: string, tool: string): string {
  return `${workspaceId}/${tool}`;
}

/** Move a desktop tool's icon on a workspace's home desktop. */
export function placeToolIcon(doc: WorkspaceDoc, workspaceId: string, tool: string, position: { x: number; y: number }, stamp: Stamp): WorkspaceDoc {
  return create(doc, 'toolIcons', toolIconId(workspaceId, tool), { owner: { workspaceId, tool }, position }, stamp);
}

/**
 * Put a tool's icon in a Home box, or (null) back on the desktop. An icon
 * nobody moved has no entry yet: then one is made, standing at `position`.
 */
export function boxToolIcon(
  doc: WorkspaceDoc, workspaceId: string, tool: string, position: { x: number; y: number }, box: string | null, stamp: Stamp,
): WorkspaceDoc {
  const id = toolIconId(workspaceId, tool);
  return id in doc.toolIcons
    ? update(doc, 'toolIcons', id, 'box', box, stamp)
    : create(doc, 'toolIcons', id, { owner: { workspaceId, tool }, position, box }, stamp);
}

/** Drop tombstones older than `maxAgeMs`. A replica offline longer than that may bring them back. */
export function pruneTombstones(doc: WorkspaceDoc, now: number, maxAgeMs: number): WorkspaceDoc {
  const out: { [N in TableName]?: AnyTable } = {};
  for (const name of TABLE_NAMES) {
    const kept: { [id: string]: AnyEntry } = {};
    for (const [id, entry] of Object.entries(doc[name] as AnyTable)) {
      const alive = entry.alive;
      if (alive && alive.value === false && alive.stamp.wall < now - maxAgeMs) continue;
      kept[id] = entry;
    }
    out[name] = kept;
  }
  return { version: DOC_VERSION, ...out } as WorkspaceDoc;
}

// ---------------------------------------------------------------------------
// Reading
// ---------------------------------------------------------------------------

export type Live<F> = { readonly id: string } & F;

/** The current values of one entry, or null if it is deleted or unknown. */
export function get<N extends TableName>(doc: WorkspaceDoc, table: N, id: string): Live<Tables[N]> | null {
  const entry = (doc[table] as AnyTable)[id];
  if (!entry || entry.alive?.value !== true) return null;
  const out: { [field: string]: unknown } = { id };
  for (const [field, register] of Object.entries(entry)) {
    if (field !== 'alive') out[field] = register.value;
  }
  return out as unknown as Live<Tables[N]>;
}

/** All live entries of a table, sorted by id so every replica lists them in the same order. */
export function live<N extends TableName>(doc: WorkspaceDoc, table: N): Live<Tables[N]>[] {
  return Object.keys(doc[table]).sort()
    .map(id => get(doc, table, id))
    .filter((x): x is Live<Tables[N]> => x !== null);
}

/** Windows to show: live, in a live workspace. */
export function visibleWindows(doc: WorkspaceDoc): Live<WindowFields>[] {
  return live(doc, 'windows').filter(w => get(doc, 'workspaces', w.meta.workspaceId) !== null);
}

/**
 * Cables to draw: live, with both windows shown. Closing a window doesn't delete
 * its cables; they're hidden, and come back if the window does.
 */
export function visibleCables(doc: WorkspaceDoc): Live<CableFields>[] {
  const shown = new Set(visibleWindows(doc).map(w => w.id));
  return live(doc, 'cables').filter(c => shown.has(c.ends.fromWindowId) && shown.has(c.ends.toWindowId));
}

// ---------------------------------------------------------------------------
// Migration from the version 1 format (one timestamp per object, no tombstones)
// ---------------------------------------------------------------------------

export interface DocV1 {
  version: 1;
  workspaces: {
    id: string; name: string; updatedAt?: number;
    hLinks: ({ id: string; label: string | null; x: number; y: number; updatedAt?: number } & Omit<HLinkFields['target'], 'workspaceId'>)[];
  }[];
  windows: {
    id: string; pluginName: string; title: string; workspaceId: string; minimized: boolean;
    x: number; y: number; width: number; height: number; updatedAt?: number; pluginState?: unknown;
  }[];
  cables: (CableEnds & { updatedAt?: number })[];
}

/**
 * Convert a v1 doc. v1 timestamps become stamps from replica 'v1'.
 *
 * v1 created its first workspace with updatedAt 0 and never changed it, so
 * every device had its own "Workspace 1" (the duplicate-workspace bug). Those
 * all become the shared default workspace, together with their windows and links.
 */
export function fromV1(v1: DocV1): WorkspaceDoc {
  const stampOf = (updatedAt?: number): Stamp => ({ wall: updatedAt ?? 0, counter: 0, replica: 'v1' });
  const wsId = (ws: { id: string; updatedAt?: number }) => (ws.updatedAt ?? 0) === 0 ? DEFAULT_WORKSPACE_ID : ws.id;
  const renamed = new Map(v1.workspaces.map(ws => [ws.id, wsId(ws)]));
  const toWsId = (id: string) => renamed.get(id) ?? id;

  let doc = emptyDoc();
  for (const ws of v1.workspaces) {
    if (wsId(ws) !== DEFAULT_WORKSPACE_ID) doc = create(doc, 'workspaces', ws.id, { name: ws.name }, stampOf(ws.updatedAt));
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
export function parseDoc(raw: unknown): WorkspaceDoc | null {
  if (!raw || typeof raw !== 'object') return null;
  const r = raw as { version?: unknown };
  if (r.version === 1) {
    const v1 = raw as DocV1;
    return Array.isArray(v1.workspaces) && Array.isArray(v1.windows) && Array.isArray(v1.cables) ? fromV1(v1) : null;
  }
  if (r.version !== DOC_VERSION) return null;
  const doc = raw as Record<string, unknown>;
  const isTable = (t: unknown) => !!t && typeof t === 'object' && !Array.isArray(t);
  // Tables added later (e.g. windowState) are missing from older v2 docs: start them empty.
  const out: Record<string, unknown> = { version: DOC_VERSION };
  for (const name of TABLE_NAMES) {
    if (doc[name] === undefined) out[name] = {};
    else if (isTable(doc[name])) out[name] = doc[name];
    else return null;
  }
  return movePluginStateField(out as WorkspaceDoc);
}

/**
 * The first v2 docs kept the viewer's location in a `pluginState` register of
 * the window. Move it to windowState, keeping its stamp, so every replica makes
 * the same change and a newer location set since still wins.
 */
function movePluginStateField(doc: WorkspaceDoc): WorkspaceDoc {
  let out = doc;
  for (const [id, entry] of Object.entries(doc.windows as AnyTable)) {
    const legacy = entry.pluginState;
    if (!legacy) continue;
    const { pluginState: _, ...rest } = entry;
    out = { ...out, windows: { ...out.windows, [id]: rest } } as WorkspaceDoc;
    const plugin = (entry.meta?.value as { pluginName?: string } | undefined)?.pluginName;
    if (plugin === VIEWER_PLUGIN && legacy.value != null) {
      out = setWindowState(out, id, VIEWER_LOCATION_KEY, legacy.value, legacy.stamp);
    }
  }
  return out;
}

// ---------------------------------------------------------------------------
// Helpers
// ---------------------------------------------------------------------------

function forEachRegister(doc: WorkspaceDoc, f: (r: Register<unknown>) => void): void {
  for (const name of TABLE_NAMES) {
    for (const entry of Object.values(doc[name] as AnyTable)) {
      for (const register of Object.values(entry)) f(register);
    }
  }
}

/** JSON with object keys sorted, so equal values always serialise the same way. */
export function canonicalJson(value: unknown): string {
  return JSON.stringify(value, (_key, v) =>
    v && typeof v === 'object' && !Array.isArray(v)
      ? Object.fromEntries(Object.keys(v).sort().map(k => [k, v[k]]))
      : v) ?? 'undefined';
}
