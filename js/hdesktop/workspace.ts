/*
 * Workspace view: the desktop's windows, taskbar and workspaces.
 *
 * The synced state lives in a WorkspaceDoc (workspace/doc.ts), kept in sync
 * across tabs, devices and the server by workspace/browser.ts. This module
 * does two things:
 *
 *   render(doc)  make the screen match the doc: open, close, move and minimise
 *                windows, draw cables, refresh the home desktop.
 *   UI -> edit   when the user changes something, write the new value into the
 *                doc, but only if the doc says something different.
 *
 * Edits only happen when screen and doc differ, and render makes them equal,
 * so rendering never causes an edit and the two can't loop. One exception: a
 * doc with no workspace left (see renderWorkspaces) gets the default back, once.
 *
 * A window is synced only if main.ts knows how to reopen it (node plugins, the
 * viewer). Other windows (debug, one-off plugin scripts) stay local to the tab.
 * Plugins keep their own state with windowState (`win.state` in pluginUI.ts).
 * Also local, never synced: which workspace this tab shows, focus, stacking.
 *
 * Each window's titlebar badge says which of these it is: local to the tab,
 * synced, synced with shared plugin state (CRDT), or synced but offline.
 */

declare var htmx: any;

import { createWindow, WindowBadge, WindowHandle, WindowOptions } from '../widget.js';
import { i18n, tr } from '../i18n.js';
import * as NodeGraph from './nodeGraph.js';
import * as Presence from './presence.js';
import * as Theme from '../theme.js';
import * as Doc from '../workspace/doc.js';
import * as Text from '../workspace/text.js';
import type { CableEnds, Live, TextOwner, WindowFields, WorkspaceDoc } from '../workspace/doc.js';
import type { WorkspaceStore } from '../workspace/browser.js';
import { uid } from '../uid.js';

// ---------------------------------------------------------------------------
// Types
// ---------------------------------------------------------------------------

/** A file shortcut on the home desktop, flattened for home.ts. */
export interface HLink {
  id: string;
  targetId: string;
  path: string;
  clientPath: string;
  mime: string;
  icon: string;
  mtime: string;
  atime: string;
  size: string;
  label: string | null;
  x: number;
  y: number;
  /** The Home box it's in, if any. */
  box: string | null;
}

/** A box on the Home desktop: an icon holding other icons. */
export interface HomeBox { id: string; name: string; x: number; y: number }

/** Something on the Home desktop: a file link, a tool's icon, or a box. */
export type HomeRef =
  | { kind: 'link'; id: string }
  | { kind: 'tool'; key: string }
  | { kind: 'box'; id: string };

/** An icon and where it stands. */
export interface HomePlace { ref: HomeRef; x: number; y: number }

/** What main.ts knows about plugins: which windows can be reopened, and how. */
export interface WindowKinds {
  /** Windows of this plugin can be reopened from the doc, so they are synced. */
  canReopen(pluginName: string): boolean;
  /** Reopen a window described by the doc. Must call openWindow with its id. */
  reopen(win: Live<WindowFields>): void;
}

interface ManagedWindow {
  handle: WindowHandle;
  pluginName: string;
  title: string;
  workspaceId: string;
  minimized: boolean;
  /** In the doc (see the header). */
  synced: boolean;
  /** Shown, so written to the doc: until then the doc not having it doesn't mean it was closed. */
  shown: boolean;
  /** The plugin keeps state with windowState. */
  usesState: boolean;
}

type Geometry = WindowFields['geometry'];

/** One key of a window's plugin state (see the plugin API in pluginUI.ts). */
export interface SharedValue<T> {
  get(): T;
  set(value: T): void;
  /** Called when the value changes elsewhere (not for this window's own set). Returns unsubscribe. */
  subscribe(cb: (value: T) => void): () => void;
}

/**
 * A shared text (see the plugin API in pluginUI.ts): concurrent edits from
 * several tabs merge character by character instead of one overwriting the other.
 */
export interface SharedText {
  get(): string;
  /** Make the text `value`; only the changed span is recorded as an edit. */
  set(value: string): void;
  /**
   * Called when the text changes elsewhere. `moveIndex` maps an index of the
   * previous text (e.g. a caret) to the same place in the new one.
   */
  subscribe(cb: (value: string, moveIndex: (index: number) => number) => void): () => void;
}

interface TextSubscription {
  owner: TextOwner;
  /** The layout this subscriber last saw. */
  seen: Text.Layout;
  cb: (value: string, moveIndex: (index: number) => number) => void;
}

interface StateSubscription {
  windowId: string;
  key: string;
  initial: unknown;
  /** canonicalJson of the last value this subscriber has seen. */
  seen: string;
  cb: (value: any) => void;
}

// ---------------------------------------------------------------------------
// State (per tab)
// ---------------------------------------------------------------------------

const SESSION_WS_KEY = 'noodleos-active-ws';

let store: WorkspaceStore | null = null;
let kinds: WindowKinds | null = null;

const windows         = new Map<string, ManagedWindow>();
const workspaceLayers = new Map<string, HTMLElement>();
const chipEls         = new Map<string, HTMLElement>();
let activeWorkspaceId = sessionStorage.getItem(SESSION_WS_KEY) ?? Doc.DEFAULT_WORKSPACE_ID;
let focusedWindowId: string | null = null;
/** Set while reopening a window from the doc, so it lands in its own workspace. */
let reopeningInWorkspace: string | null = null;

const homeListeners: Array<() => void> = [];
const stateSubscriptions = new Set<StateSubscription>();
const textSubscriptions = new Set<TextSubscription>();
/** Plugin state of windows that aren't synced: kept in this tab only. */
const localState = new Map<string, unknown>();
let lastHomeKey = '';

let chipContainer: HTMLElement | null = null;
let workspaceBtnEl: HTMLElement | null = null;
let presenceEl: HTMLElement | null = null;
let wsPopup: HTMLElement | null = null;

// ---------------------------------------------------------------------------
// Init
// ---------------------------------------------------------------------------

export function init(theStore: WorkspaceStore, theKinds: WindowKinds): void {
  store = theStore;
  kinds = theKinds;

  const taskbar = document.createElement('div');
  taskbar.id = 'noodleos-taskbar';

  workspaceBtnEl = document.createElement('button');
  workspaceBtnEl.id = 'noodleos-workspace-btn';
  workspaceBtnEl.className = 'noodleos-workspace-btn';
  workspaceBtnEl.addEventListener('click', toggleWsPopup);

  chipContainer = document.createElement('div');
  chipContainer.className = 'noodleos-taskbar-chips';

  // The sidebar's toggle, left of the workspaces (Home has no control panel).
  const sidebarBtn = document.createElement('button');
  sidebarBtn.className = 'noodleos-taskbar-panel-btn tooltip';
  sidebarBtn.setAttribute('data-action', 'toggle-sidebar');
  inLanguage(() => sidebarBtn.setAttribute('data-tooltip', i18n().toggle_sidebar));
  sidebarBtn.innerHTML = '<i class="bx bx-sidebar"></i>';

  taskbar.appendChild(sidebarBtn);
  if (!i18n().noLogin) taskbar.appendChild(roomChip());
  taskbar.appendChild(workspaceBtnEl);
  // Who else is here (see "Presence" below), before this tab's own controls.
  presenceEl = document.createElement('div');
  presenceEl.className = 'noodleos-taskbar-presence';

  taskbar.appendChild(chipContainer);
  taskbar.appendChild(presenceEl);
  taskbar.appendChild(makeTaskbarPanel());
  document.body.appendChild(taskbar);
  document.body.classList.add('has-taskbar');

  document.addEventListener('click', (e) => {
    if (wsPopup && !wsPopup.contains(e.target as Node) &&
        !workspaceBtnEl!.contains(e.target as Node)) {
      closeWsPopup();
    }
  });

  NodeGraph.onCableChangedListener(writeCables);
  // A minimised node window keeps its ports and cables, docked on its chip.
  NodeGraph.setDockLookup(id => windows.get(id)?.minimized ? chipEls.get(id) ?? null : null);
  window.addEventListener('resize', () => NodeGraph.relayout());
  chipContainer.addEventListener('transitionend', () => NodeGraph.relayout());
  store.onStatus(() => { for (const id of windows.keys()) updateBadge(id); });
  store.onRender(render);
  Presence.init(here, renderPresence);
}

/** Which room this desktop is: one's own, or a shared one. Clicked, the Users tool, where rooms are changed. */
function roomChip(): HTMLElement {
  const room = i18n().room;
  const chip = document.createElement('button');
  chip.className = 'noodleos-taskbar-room tooltip' + (room === null ? '' : ' is-shared');
  chip.setAttribute('data-action', 'people-window');
  chip.setAttribute('data-at', 'rooms');
  chip.setAttribute('data-tooltip', room === null ? tr('You are in your own room') : tr('You are in the room "{room}", shared with others', { room }));
  const icon = document.createElement('i');
  icon.className = `bx ${room === null ? 'bx-home-alt' : 'bx-door-open'}`;
  chip.append(icon, room ?? tr('My room'));
  return chip;
}

/** Render again, e.g. after plugins registered and more windows can be reopened. */
export function rerender(): void {
  if (store) render(store.doc());
}

// ---------------------------------------------------------------------------
// Render: make the screen match the doc
// ---------------------------------------------------------------------------

function render(doc: WorkspaceDoc): void {
  renderWorkspaces(doc);
  renderWindows(doc);
  renderCables(doc);
  applyVisibility();
  refreshChips();
  notifyHomeIfChanged();
  notifyStateSubscribers();
  notifyTextSubscribers();
  renderPresence();
}

function renderWorkspaces(doc: WorkspaceDoc): void {
  const live = Doc.live(doc, 'workspaces');
  // Deleting keeps the last workspace, but two tabs or devices can each delete
  // one of the last two at once. Bring the default back, or nothing could show.
  // After this render (no nested dispatch); a no-op if it's already back.
  if (live.length === 0) queueMicrotask(() => store?.edit((d, stamp) => Doc.live(d, 'workspaces').length ? d
    : Doc.create(d, 'workspaces', Doc.DEFAULT_WORKSPACE_ID, { name: Doc.DEFAULT_WORKSPACE_NAME }, stamp)));
  for (const ws of live) ensureWorkspaceLayer(ws.id);
  if (!live.some(ws => ws.id === activeWorkspaceId)) {
    activeWorkspaceId = live[0]?.id ?? Doc.DEFAULT_WORKSPACE_ID;
    sessionStorage.setItem(SESSION_WS_KEY, activeWorkspaceId);
  }
  renderWorkspaceLabel();
}

function renderWindows(doc: WorkspaceDoc): void {
  const wanted = new Map(Doc.visibleWindows(doc).map(w => [w.id, w]));

  for (const [id, w] of windows) {
    if (w.synced && w.shown && !wanted.has(id)) closeWindowNow(id);
  }
  for (const win of wanted.values()) {
    const open = windows.get(win.id);
    if (open) applyToWindow(win.id, open, win);
    else if (kinds?.canReopen(win.meta.pluginName)) reopenFromDoc(win);
  }
}

function reopenFromDoc(win: Live<WindowFields>): void {
  reopeningInWorkspace = win.meta.workspaceId;
  try {
    kinds!.reopen(win);
  } finally {
    reopeningInWorkspace = null;
  }
  const open = windows.get(win.id);
  if (open) applyToWindow(win.id, open, win);
}

function applyToWindow(id: string, open: ManagedWindow, win: Live<WindowFields>): void {
  const root = open.handle.root;
  if (!sameValue(readGeometry(root), win.geometry)) {
    root.style.left   = win.geometry.x + 'px';
    root.style.top    = win.geometry.y + 'px';
    root.style.width  = win.geometry.width + 'px';
    root.style.height = win.geometry.height + 'px';
    root.dispatchEvent(new CustomEvent('noodleos:windowmoved'));
  }
  if (open.workspaceId !== win.meta.workspaceId) {
    open.workspaceId = win.meta.workspaceId;
    ensureWorkspaceLayer(open.workspaceId).appendChild(root);
  }
  setMinimized(id, win.minimized, true);
}

function renderCables(doc: WorkspaceDoc): void {
  const wanted  = byCableId(Doc.visibleCables(doc).map(c => c.ends).filter(bothWindowsOpen));
  const current = byCableId(NodeGraph.getCables().filter(bothWindowsOpen));
  for (const [id, ends] of current) if (!wanted.has(id)) NodeGraph.removeCableBetween(ends);
  for (const [id, ends] of wanted) if (!current.has(id)) NodeGraph.addCableBetween(ends);
}

function notifyStateSubscribers(): void {
  for (const sub of stateSubscriptions) {
    const value = readState(sub.windowId, sub.key, sub.initial);
    const seen = Doc.canonicalJson(value);
    if (seen === sub.seen) continue;
    sub.seen = seen;
    sub.cb(value);
  }
}

function notifyTextSubscribers(): void {
  for (const sub of textSubscriptions) {
    const now = readTextLayout(sub.owner);
    const own = writingText !== null && sameOwner(writingText, sub.owner);
    if (own || now.text === sub.seen.text) { sub.seen = now; continue; }
    const before = sub.seen;
    sub.seen = now;
    sub.cb(now.text, i => Text.moveIndex(before, now, i));
  }
}

function notifyHomeIfChanged(): void {
  const key = activeWorkspaceId + Doc.canonicalJson([getHLinks(), getToolIcons(), getHomeBoxes()]);
  if (key === lastHomeKey) return;
  lastHomeKey = key;
  for (const cb of homeListeners) cb();
}

// ---------------------------------------------------------------------------
// UI -> edit: write what the screen shows into the doc, if it differs
// ---------------------------------------------------------------------------

function writeWindowField<K extends keyof WindowFields>(id: string, field: K, value: WindowFields[K]): void {
  if (!store) return;
  const current = Doc.get(store.doc(), 'windows', id);
  if (!current || sameValue(current[field], value)) return;
  store.edit((doc, stamp) => Doc.update(doc, 'windows', id, field, value, stamp));
}

/** A synced window was shown for the first time: add it to the doc. */
function writeOpened(id: string): void {
  const w = windows.get(id);
  if (!store || !w?.synced || Doc.get(store.doc(), 'windows', id)) return;
  const fields: WindowFields = {
    meta: { pluginName: w.pluginName, title: w.title, workspaceId: w.workspaceId },
    geometry: readGeometry(w.handle.root),
    minimized: w.minimized,
  };
  store.edit((doc, stamp) => Doc.create(doc, 'windows', id, fields, stamp));
}

function writeClosed(id: string): void {
  if (!store || !Doc.get(store.doc(), 'windows', id)) return;
  store.edit((doc, stamp) => Doc.remove(doc, 'windows', id, stamp));
}

/** The user connected or removed a cable: make the doc's cables between open windows match. */
function writeCables(): void {
  if (!store) return;
  const onScreen = byCableId(NodeGraph.getCables().filter(bothWindowsOpen));
  const inDoc    = byCableId(Doc.visibleCables(store.doc()).map(c => c.ends).filter(bothWindowsOpen));
  const added    = [...onScreen].filter(([id]) => !inDoc.has(id));
  const removed  = [...inDoc.keys()].filter(id => !onScreen.has(id));
  if (added.length === 0 && removed.length === 0) return;
  store.edit((doc, stamp) => {
    for (const [id, ends] of added) doc = Doc.create(doc, 'cables', id, { ends }, stamp);
    for (const id of removed) doc = Doc.remove(doc, 'cables', id, stamp);
    return doc;
  });
}

// ---------------------------------------------------------------------------
// Plugin state (the `win.state(key, initial)` API, see pluginUI.ts)
// ---------------------------------------------------------------------------

export function windowState<T>(windowId: string, key: string, initial: T): SharedValue<T> {
  markUsesState(windowId);
  return {
    get: () => readState(windowId, key, initial) as T,
    set: value => writeState(windowId, key, value),
    subscribe: cb => {
      const sub: StateSubscription = {
        windowId, key, initial, cb,
        seen: Doc.canonicalJson(readState(windowId, key, initial)),
      };
      stateSubscriptions.add(sub);
      return () => { stateSubscriptions.delete(sub); };
    },
  };
}

function isSynced(windowId: string): boolean {
  return !!store && (windows.get(windowId)?.synced ?? false);
}

function readState(windowId: string, key: string, initial: unknown): unknown {
  const value = isSynced(windowId)
    ? Doc.getWindowState(store!.doc(), windowId, key)
    : localState.get(Doc.windowStateId(windowId, key));
  return value === undefined ? initial : value;
}

function writeState(windowId: string, key: string, value: unknown): void {
  const json = Doc.canonicalJson(value);
  // This window's own subscribers already know: don't call them back.
  for (const sub of stateSubscriptions) {
    if (sub.windowId === windowId && sub.key === key) sub.seen = json;
  }
  if (!isSynced(windowId)) {
    localState.set(Doc.windowStateId(windowId, key), value);
    return;
  }
  if (json === Doc.canonicalJson(Doc.getWindowState(store!.doc(), windowId, key))) return;
  store!.edit((doc, stamp) => Doc.setWindowState(doc, windowId, key, value, stamp));
}

// ---------------------------------------------------------------------------
// Shared text (the `win.text(key)` API, see pluginUI.ts)
// ---------------------------------------------------------------------------

/** Texts of windows that aren't synced: a doc of their own, in this tab only. */
let localTexts = Doc.emptyDoc();
let localClock = Doc.newClock('local');
/** The text this tab is writing right now: its own subscribers aren't called back. */
let writingText: TextOwner | null = null;

const sameOwner = (a: TextOwner, b: TextOwner) => a.windowId === b.windowId && a.key === b.key;

export function windowText(windowId: string, key: string): SharedText {
  markUsesState(windowId);
  const owner: TextOwner = { windowId, key };
  return {
    get: () => readTextLayout(owner).text,
    set: value => writeText(owner, value),
    subscribe: cb => {
      const sub: TextSubscription = { owner, cb, seen: readTextLayout(owner) };
      textSubscriptions.add(sub);
      return () => { textSubscriptions.delete(sub); };
    },
  };
}

function readTextLayout(owner: TextOwner): Text.Layout {
  return Text.layout(isSynced(owner.windowId) ? store!.doc() : localTexts, owner);
}

function writeText(owner: TextOwner, value: string): void {
  if (value === readTextLayout(owner).text) return;
  writingText = owner;
  try {
    if (isSynced(owner.windowId)) {
      store!.edit((doc, stamp) => Text.setText(doc, owner, value, stamp));
    } else {
      const { clock, stamp } = Doc.tick(localClock, Date.now());
      localClock = clock;
      localTexts = Text.setText(localTexts, owner, value, stamp);
    }
  } finally {
    writingText = null;
  }
  const now = readTextLayout(owner);
  for (const sub of textSubscriptions) if (sameOwner(sub.owner, owner)) sub.seen = now;
}

// ---------------------------------------------------------------------------
// Windows
// ---------------------------------------------------------------------------

export function openWindow(pluginName: string, opts: WindowOptions = {}): WindowHandle {
  if (!chipContainer) return createWindow(opts);  // before init

  const workspaceId = reopeningInWorkspace ?? activeWorkspaceId;
  // A window that comes from the document (someone else opened it, or this
  // page just loaded) doesn't take the focus from what the person is doing.
  const handle = createWindow({ ...opts, container: ensureWorkspaceLayer(workspaceId), background: reopeningInWorkspace !== null });
  const id = handle.id;

  const mw: ManagedWindow = {
    handle,
    pluginName,
    title: opts.title ?? pluginName,
    workspaceId,
    minimized: false,
    synced: !opts.transient && (kinds?.canReopen(pluginName) ?? false),
    shown: false,
    usesState: false,
  };
  windows.set(id, mw);
  updateBadge(id);

  handle.onFocus    = () => { focusedWindowId = id; updateAllChips(); Presence.moved(); };
  handle.onMinimize = () => minimizeWindow(id);
  handle.onClose    = () => {
    windows.delete(id);
    for (const sub of stateSubscriptions) if (sub.windowId === id) stateSubscriptions.delete(sub);
    for (const sub of textSubscriptions) if (sub.owner.windowId === id) textSubscriptions.delete(sub);
    for (const key of localState.keys()) if (key.startsWith(id + '/')) localState.delete(key);
    removeChip(id);
    if (focusedWindowId === id) focusedWindowId = null;
    Presence.moved();
    NodeGraph.onWindowClosed(id);
    writeClosed(id);
  };

  if (NodeGraph.hasPending(pluginName)) {
    NodeGraph.onWindowCreated(id, handle.root, pluginName);
  }

  // Moves end with dragend; CSS resizes only with a mouseup. Both write the
  // geometry, which is a no-op unless it changed (a plain click changes nothing).
  const writeGeometry = () => writeWindowField(id, 'geometry', readGeometry(handle.root));
  handle.root.addEventListener('noodleos:windowdragend', writeGeometry);
  handle.root.addEventListener('mouseup',               writeGeometry, true);
  handle.root.addEventListener('noodleos:windowshown',   () => { mw.shown = true; writeOpened(id); }, { once: true });

  if (workspaceId === activeWorkspaceId) createChip(mw, id);
  return handle;
}

// ---------------------------------------------------------------------------
// Sync badge
// ---------------------------------------------------------------------------

/** How far a window, or a plugin's windows, sync: local to the tab, synced windows, or live shared state (CRDT). */
export type SyncLevel = 'local' | 'synced' | 'live';

/** The badge for a sync level: windows show it in their titlebar, Settings → Plugins on each plugin. */
export function syncLevelBadge(level: SyncLevel): WindowBadge {
  switch (level) {
    case 'local':  return { icon: 'bx-desktop',   label: tr('Local to this tab: not synced') };
    case 'synced': return { icon: 'bx-cloud',     label: tr('Synced: position and size follow you across tabs and devices') };
    case 'live':   return { icon: 'bx-git-merge', tone: 'live', label: tr('Live: shared plugin state (CRDT), follows you across tabs and devices') };
  }
}

function syncBadge(mw: ManagedWindow): WindowBadge {
  if (mw.synced && store?.isOffline()) {
    return { icon: 'bx-wifi-off', tone: 'warning',
             label: tr('Synced, but offline: changes are kept and sent when the server is back') };
  }
  return syncLevelBadge(!mw.synced ? 'local' : mw.usesState ? 'live' : 'synced');
}

/**
 * How a plugin's windows sync. Only windows that can be reopened from the
 * workspace sync at all; they're live once the plugin keeps shared state or
 * text in them, which shows in an open window or in what the workspace doc
 * holds from earlier (any tab or device). A plugin never opened yet shows as
 * synced: whether it keeps state is only known once it does.
 */
export function pluginSync(pluginName: string): SyncLevel {
  if (!kinds?.canReopen(pluginName)) return 'local';
  for (const mw of windows.values()) if (mw.pluginName === pluginName && mw.usesState) return 'live';
  if (store) {
    const doc = store.doc();
    // Its windows, closed ones too: their state stays in the doc.
    const ids = new Set(Object.entries(doc.windows)
      .filter(([, e]) => (e.meta?.value as { pluginName?: string } | undefined)?.pluginName === pluginName)
      .map(([id]) => id));
    const owned = (o: { windowId: string }) => ids.has(o.windowId);
    if (Doc.live(doc, 'windowState').some(s => owned(s.owner)) || Doc.live(doc, 'textRuns').some(t => owned(t.owner))) return 'live';
  }
  return 'synced';
}

function updateBadge(id: string): void {
  const mw = windows.get(id);
  if (mw) mw.handle.setBadge(syncBadge(mw));
}

function markUsesState(id: string): void {
  const mw = windows.get(id);
  if (!mw || mw.usesState) return;
  mw.usesState = true;
  updateBadge(id);
}

/** Bring a window to the front: switch to its workspace and restore it if minimised. */
export function focusWindow(id: string): void {
  const mw = windows.get(id);
  if (!mw) return;
  if (mw.workspaceId !== activeWorkspaceId) switchWorkspace(mw.workspaceId);
  if (mw.minimized) restoreWindow(id);
  else mw.handle.restore();
}

/** An open window of the plugin in the active workspace, if any. */
export function findPluginWindow(pluginName: string): string | null {
  for (const [id, mw] of windows) {
    if (mw.pluginName === pluginName && mw.workspaceId === activeWorkspaceId) return id;
  }
  return null;
}

export function windowHandle(id: string): WindowHandle | null {
  return windows.get(id)?.handle ?? null;
}

/** Close every window a plugin has open, as if the person did. True: there was one. */
export function closePluginWindows(pluginName: string): boolean {
  const theirs = [...windows.values()].filter(mw => mw.pluginName === pluginName);
  for (const mw of theirs) mw.handle.close();
  return theirs.length > 0;
}

/** Close without animation. Used when the doc says the window is gone. */
function closeWindowNow(id: string): void {
  const mw = windows.get(id);
  if (!mw) return;
  mw.handle.root.style.display = 'none';  // bypass onMinimize; close() fires synchronously
  mw.handle.close();
}

/**
 * Show or hide a window as minimised. Screen only; callers decide whether to
 * write. `background`: the change came from the document, so a window coming
 * back doesn't take the focus.
 */
function setMinimized(id: string, minimized: boolean, background = false): void {
  const mw = windows.get(id);
  if (!mw || mw.minimized === minimized) return;
  mw.minimized = minimized;
  if (minimized) {
    mw.handle.root.style.display = 'none';
    if (focusedWindowId === id) focusedWindowId = null;
  } else {
    mw.handle.restore(background);
  }
  Presence.moved();
  updateChip(id);
  NodeGraph.relayout(id);
}

function minimizeWindow(id: string): void {
  setMinimized(id, true);
  writeWindowField(id, 'minimized', true);
}

function restoreWindow(id: string): void {
  setMinimized(id, false);
  writeWindowField(id, 'minimized', false);
}

export function toggleMinimizeAllWindows(): void {
  const active = [...windows.values()].filter(mw => mw.workspaceId === activeWorkspaceId);
  const allMinimized = active.length > 0 && active.every(mw => mw.minimized);
  for (const mw of active) {
    if (allMinimized) restoreWindow(mw.handle.id);
    else minimizeWindow(mw.handle.id);
  }
}

function readGeometry(root: HTMLElement): Geometry {
  return {
    x:      parseInt(root.style.left)   || 0,
    y:      parseInt(root.style.top)    || 0,
    width:  parseInt(root.style.width)  || 400,
    height: parseInt(root.style.height) || 300,
  };
}

// ---------------------------------------------------------------------------
// Workspaces
// ---------------------------------------------------------------------------


function ensureWorkspaceLayer(wsId: string): HTMLElement {
  const existing = workspaceLayers.get(wsId);
  if (existing) return existing;
  const layer = document.createElement('div');
  layer.className = 'noodleos-workspace-layer';
  document.body.appendChild(layer);
  workspaceLayers.set(wsId, layer);
  return layer;
}

function applyVisibility(): void {
  for (const [wsId, layer] of workspaceLayers) {
    layer.style.display = wsId === activeWorkspaceId ? '' : 'none';
  }
  for (const [id, mw] of windows) {
    NodeGraph.onWindowVisible(id, mw.workspaceId === activeWorkspaceId);
  }
}

function addWorkspace(): void {
  if (!store) return;
  const id = uid();
  const name = tr('Workspace {n}', { n: Doc.live(store.doc(), 'workspaces').length + 1 });
  store.edit((doc, stamp) => Doc.create(doc, 'workspaces', id, { name }, stamp));
  switchWorkspace(id);
}

/**
 * Delete a workspace and everything on it, after asking. The last one stays:
 * there must always be a workspace to show.
 */
function deleteWorkspace(id: string): void {
  if (!store) return;
  const doc = store.doc();
  const all = Doc.live(doc, 'workspaces');
  const ws = all.find(w => w.id === id);
  if (!ws || all.length <= 1) return;

  const count = (n: number, what: string) => n ? `${n} ${what}${n === 1 ? '' : 's'}` : '';
  const contents = [
    count(Doc.visibleWindows(doc).filter(w => w.meta.workspaceId === id).length, 'window'),
    count(Doc.live(doc, 'hLinks').filter(h => h.target.workspaceId === id).length, 'Home link'),
  ].filter(Boolean).join(' and ');
  closeWsPopup();
  if (!confirm(`Delete workspace "${ws.name}"?${contents ? ` Its ${contents} will be removed too.` : ''} This can't be undone.`)) return;

  if (id === activeWorkspaceId) switchWorkspace(all.find(w => w.id !== id)!.id);
  store.edit((d, stamp) => Doc.removeWorkspace(d, id, stamp));
  // Windows that aren't in the doc (local to this tab) go too, then the layer.
  for (const [winId, mw] of windows) if (mw.workspaceId === id) closeWindowNow(winId);
  workspaceLayers.get(id)?.remove();
  workspaceLayers.delete(id);
}

/** Show another workspace in this tab. Local: other tabs keep showing theirs. */
function switchWorkspace(toId: string): void {
  if (toId === activeWorkspaceId) return;
  activeWorkspaceId = toId;
  sessionStorage.setItem(SESSION_WS_KEY, toId);
  focusedWindowId = null;
  applyVisibility();
  refreshChips();
  renderWorkspaceLabel();
  closeWsPopup();
  notifyHomeIfChanged();
  Presence.moved();
  renderPresence();
}

// ---------------------------------------------------------------------------
// Presence: who else has this document open, and where (./presence.ts)
//
// Shown in three places, each a small stack of avatars:
//   the taskbar          everyone else; a click goes to where they are
//   a window's titlebar  those with that window in front
//   the workspace list   those showing that workspace
// ---------------------------------------------------------------------------

/** Where this tab is: its workspace, and the window in front if other tabs have it too. */
function here(): Presence.Here {
  const mw = focusedWindowId ? windows.get(focusedWindowId) : undefined;
  return { workspace: activeWorkspaceId, window: mw && mw.synced && !mw.minimized ? focusedWindowId : null };
}

/** In words, for an avatar's tooltip: "Workspace 2 · Text Source". */
function whereabouts(peer: Presence.Peer): string {
  if (!store) return '';
  const doc = store.doc();
  const ws  = peer.workspace ? Doc.get(doc, 'workspaces', peer.workspace)?.name : undefined;
  const win = peer.window ? Doc.get(doc, 'windows', peer.window)?.meta.title : undefined;
  return [ws, win].filter(Boolean).join(' · ');
}

/** Go to where a peer is: their workspace, and their window if it's open here. */
function goTo(peer: Presence.Peer): void {
  if (peer.window && windows.has(peer.window)) focusWindow(peer.window);
  else if (peer.workspace && store && Doc.get(store.doc(), 'workspaces', peer.workspace)) switchWorkspace(peer.workspace);
}

function renderPresence(): void {
  if (!presenceEl) return;
  const peers = Presence.peers();

  // The taskbar: everyone; those in another workspace are dimmed. Then, where
  // there are logins, a way to the Users tool: who each of them is, and the rooms.
  presenceEl.replaceChildren(...peers.map(peer => {
    const el = Presence.avatar(peer, whereabouts(peer));
    el.classList.toggle('presence-elsewhere', peer.workspace !== activeWorkspaceId);
    el.addEventListener('click', () => goTo(peer));
    return el;
  }));
  if (window.noodleos?._jsPlugins?.some(p => p.name === 'Users')) {
    const people = document.createElement('button');
    people.className = 'noodleos-taskbar-panel-btn tooltip';
    people.setAttribute('data-action', 'people-window');
    people.setAttribute('data-tooltip', tr('People and rooms'));
    people.setAttribute('aria-label', tr('People and rooms'));
    people.innerHTML = '<i class="bx bx-group"></i>';
    presenceEl.appendChild(people);
  }

  // Titlebars: those with the window in front.
  for (const [id, mw] of windows) {
    const titlebar = mw.handle.root.querySelector('.noodleos-window-titlebar');
    if (!titlebar) continue;
    const there = peers.filter(p => p.window === id);
    let slot = titlebar.querySelector<HTMLElement>('.noodleos-window-presence');
    if (there.length === 0) { slot?.remove(); continue; }
    if (!slot) {
      slot = document.createElement('span');
      slot.className = 'noodleos-window-presence';
      titlebar.insertBefore(slot, titlebar.querySelector('.noodleos-window-controls'));
    }
    slot.replaceChildren(...Presence.stack(there, () => 'working in this window'));
  }
}

// ---------------------------------------------------------------------------
// Home desktop links
// ---------------------------------------------------------------------------

/** Called when the active workspace, or its home links, change. */
export function addHomeListener(cb: () => void): void {
  homeListeners.push(cb);
}

export function getHLinks(): HLink[] {
  if (!store) return [];
  const boxes = liveBoxIds();
  return Doc.live(store.doc(), 'hLinks')
    .filter(h => h.target.workspaceId === activeWorkspaceId)
    .map(h => {
      const { workspaceId: _ws, ...target } = h.target;
      return { id: h.id, ...target, label: h.label, x: h.position.x, y: h.position.y, box: inBox(h.box, boxes) };
    });
}

/** The active workspace's boxes. */
export function getHomeBoxes(): HomeBox[] {
  if (!store) return [];
  return Doc.live(store.doc(), 'boxes')
    .filter(b => b.home.workspaceId === activeWorkspaceId)
    .map(b => ({ id: b.id, name: b.name, x: b.position.x, y: b.position.y }));
}

const liveBoxIds = (): Set<string> => new Set(getHomeBoxes().map(b => b.id));

/** The box an icon says it's in, if that box is (still) there. */
const inBox = (box: string | null | undefined, boxes: Set<string>): string | null =>
  box != null && boxes.has(box) ? box : null;

export function addHLink(
  targetId: string, path: string, clientPath: string,
  mime: string, icon: string, mtime: string, atime: string, size: string,
  label: string | null,
): void {
  if (!store) return;
  const id = uid();
  const fields = {
    target: { workspaceId: activeWorkspaceId, targetId, path, clientPath, mime, icon, mtime, atime, size },
    position: freeLinkPosition(),
    label,
    box: null,
  };
  store.edit((doc, stamp) => Doc.create(doc, 'hLinks', id, fields, stamp));
}

/**
 * Where a new home link goes: the first free cell of a grid that fills down
 * from the top left, like icons on a desktop.
 */
function freeLinkPosition(): { x: number; y: number } {
  // Starts below the control panel, level with the desktop tools (home.ts).
  const CELL_W = 124, CELL_H = 140, LEFT = 24, TOP = 64;
  const rows = Math.max(1, Math.floor((window.innerHeight - TOP - 80) / CELL_H));
  const taken = [...getHLinks().filter(l => l.box === null), ...getHomeBoxes()];
  for (let i = 0; ; i++) {
    const x = LEFT + Math.floor(i / rows) * CELL_W;
    const y = TOP + (i % rows) * CELL_H;
    if (!taken.some(l => Math.abs(l.x - x) < CELL_W / 2 && Math.abs(l.y - y) < CELL_H / 2)) return { x, y };
  }
}

export function relabelHLink(id: string, label: string | null): void {
  if (!store) return;
  const current = Doc.get(store.doc(), 'hLinks', id);
  if (!current || current.label === label) return;
  store.edit((doc, stamp) => Doc.update(doc, 'hLinks', id, 'label', label, stamp));
}

export function removeHLink(id: string): void {
  if (!store || !Doc.get(store.doc(), 'hLinks', id)) return;
  store.edit((doc, stamp) => Doc.remove(doc, 'hLinks', id, stamp));
}

/** The active workspace's tool icons that were moved or boxed, by tool key: where, and in which box. */
export function getToolIcons(): Record<string, { x: number; y: number; box: string | null }> {
  if (!store) return {};
  const boxes = liveBoxIds();
  const out: Record<string, { x: number; y: number; box: string | null }> = {};
  for (const t of Doc.live(store.doc(), 'toolIcons')) {
    if (t.owner.workspaceId === activeWorkspaceId) out[t.owner.tool] = { ...t.position, box: inBox(t.box, boxes) };
  }
  return out;
}

/** Move icons on the desktop. One edit however many, so Home is drawn once. */
export function placeHomeItems(places: HomePlace[]): void {
  if (!store || places.length === 0) return;
  const ws = activeWorkspaceId;
  store.edit((doc, stamp) => places.reduce((d, { ref, x, y }) => {
    const position = { x, y };
    switch (ref.kind) {
      case 'link': return Doc.update(d, 'hLinks', ref.id, 'position', position, stamp);
      case 'tool': return Doc.placeToolIcon(d, ws, ref.key, position, stamp);
      case 'box':  return Doc.update(d, 'boxes', ref.id, 'position', position, stamp);
    }
  }, doc));
}

/**
 * Put links and tools in a box, or (null) back on the desktop. Each comes
 * with a place: where it stands when it's on the desktop.
 */
export function boxHomeItems(places: HomePlace[], box: string | null): void {
  if (!store || places.length === 0) return;
  const ws = activeWorkspaceId;
  store.edit((doc, stamp) => intoBox(doc, ws, places, box, stamp));
}

/** Make a box at a place, holding these links and tools. Answers its id. */
export function addHomeBox(name: string, at: { x: number; y: number }, members: HomePlace[]): string | null {
  if (!store) return null;
  const ws = activeWorkspaceId;
  const id = uid();
  store.edit((doc, stamp) =>
    intoBox(Doc.create(doc, 'boxes', id, { home: { workspaceId: ws }, name, position: at }, stamp), ws, members, id, stamp));
  return id;
}

export function renameHomeBox(id: string, name: string): void {
  if (!store || Doc.get(store.doc(), 'boxes', id)?.name === name) return;
  store.edit((doc, stamp) => Doc.update(doc, 'boxes', id, 'name', name, stamp));
}

/** Take a box away. What was in it is on the desktop again, where it stood before. */
export function removeHomeBox(id: string): void {
  if (!store || !Doc.get(store.doc(), 'boxes', id)) return;
  store.edit((doc, stamp) => Doc.remove(doc, 'boxes', id, stamp));
}

function intoBox(doc: WorkspaceDoc, ws: string, places: HomePlace[], box: string | null, stamp: Doc.Stamp): WorkspaceDoc {
  return places.reduce((d, { ref, x, y }) => {
    const position = { x, y };
    switch (ref.kind) {
      case 'link': {
        const placed = box === null ? Doc.update(d, 'hLinks', ref.id, 'position', position, stamp) : d;
        return Doc.update(placed, 'hLinks', ref.id, 'box', box, stamp);
      }
      case 'tool': {
        const placed = box === null ? Doc.placeToolIcon(d, ws, ref.key, position, stamp) : d;
        return Doc.boxToolIcon(placed, ws, ref.key, position, box, stamp);
      }
      case 'box': return d;   // a box isn't put in a box
    }
  }, doc);
}

// ---------------------------------------------------------------------------
// Helpers
// ---------------------------------------------------------------------------

function sameValue(a: unknown, b: unknown): boolean {
  return Doc.canonicalJson(a) === Doc.canonicalJson(b);
}

function bothWindowsOpen(ends: CableEnds): boolean {
  return windows.has(ends.fromWindowId) && windows.has(ends.toWindowId);
}

function byCableId(ends: CableEnds[]): Map<string, CableEnds> {
  return new Map(ends.map(e => [Doc.cableId(e), e]));
}

// ---------------------------------------------------------------------------
// Taskbar control panel
// ---------------------------------------------------------------------------

function makeWorkspaceLockOverlay(): HTMLElement {
  const el = document.createElement('div');
  el.id = 'workspace-lock-overlay';
  document.body.appendChild(el);
  return el;
}

/**
 * Set a label now, and again each time the page settles: the server sends the
 * strings with #index, in another language once the user picks one.
 */
function inLanguage(label: () => void): void {
  label();
  document.body.addEventListener('htmx:afterSettle', label);
}

function makeTaskbarPanel(): HTMLElement {
  const panel = document.createElement('div');
  panel.id = 'noodleos-taskbar-panel';
  panel.className = 'noodleos-taskbar-panel';

  const lockOverlay = makeWorkspaceLockOverlay();

  // Search everywhere (palette.ts): files, tools, Settings.
  const searchBtn = document.createElement('button');
  searchBtn.className = 'noodleos-taskbar-panel-btn tooltip';
  searchBtn.setAttribute('data-tooltip', tr('Search everywhere (Ctrl+K)'));
  searchBtn.setAttribute('data-action', 'search-everywhere');
  searchBtn.innerHTML = '<i class="bx bx-search"></i>';
  panel.appendChild(searchBtn);

  const minAllBtn = document.createElement('button');
  minAllBtn.className = 'noodleos-taskbar-panel-btn tooltip';
  minAllBtn.setAttribute('data-tooltip', tr('Minimize all windows'));
  minAllBtn.innerHTML = '<i class="bx bx-windows"></i>';
  minAllBtn.addEventListener('click', () => toggleMinimizeAllWindows());
  panel.appendChild(minAllBtn);

  const lockBtn = document.createElement('button');
  lockBtn.className = 'noodleos-taskbar-panel-btn tooltip';
  lockBtn.setAttribute('data-tooltip', tr('Lock workspace'));
  lockBtn.innerHTML = '<i class="bx bx-lock-open-alt"></i>';
  lockBtn.addEventListener('click', () => {
    const locked = document.body.classList.toggle('workspace-locked');
    lockBtn.setAttribute('data-tooltip', locked ? tr('Unlock workspace') : tr('Lock workspace'));
    lockBtn.innerHTML = locked
      ? '<i class="bx bx-lock-alt"></i>'
      : '<i class="bx bx-lock-open-alt"></i>';
    lockOverlay; // referenced to keep alive; visibility controlled by CSS
  });
  panel.appendChild(lockBtn);

  // Light or dark (theme.ts): the icon and tooltip show what a click switches to.
  const themeBtn = document.createElement('button');
  themeBtn.className = 'noodleos-taskbar-panel-btn tooltip';
  themeBtn.setAttribute('data-action', 'toggle-theme');
  themeBtn.innerHTML = '<i class="bx bxs-moon theme-light-only"></i><i class="bx bxs-sun theme-dark-only"></i>';
  const labelTheme = () => themeBtn.setAttribute('data-tooltip', Theme.current() === 'dark' ? i18n().control_panel_light : i18n().control_panel_dark);
  inLanguage(labelTheme);
  document.addEventListener('noodleos:themeChanged', labelTheme);
  panel.appendChild(themeBtn);

  const settingsBtn = document.createElement('button');
  settingsBtn.className = 'noodleos-taskbar-panel-btn tooltip';
  settingsBtn.setAttribute('data-tooltip', tr('Settings'));
  settingsBtn.setAttribute('data-action', 'settings-window');
  settingsBtn.innerHTML = '<i class="bx bx-cog"></i>';
  panel.appendChild(settingsBtn);

  // Last, and red only on hover: the one way out, from any target (Home too).
  if (!i18n().noLogin) {
    const logoutBtn = document.createElement('button');
    logoutBtn.className = 'noodleos-taskbar-panel-btn noodleos-taskbar-logout tooltip';
    logoutBtn.setAttribute('data-tooltip', tr('Log out'));
    logoutBtn.setAttribute('hx-post', '/logout');
    inLanguage(() => logoutBtn.setAttribute('hx-confirm', i18n().confirm_logout));
    logoutBtn.innerHTML = '<i class="bx bx-log-out"></i>';
    panel.appendChild(logoutBtn);
  }

  htmx.process(panel);
  return panel;
}

// ---------------------------------------------------------------------------
// Workspace popup
// ---------------------------------------------------------------------------

function toggleWsPopup(): void {
  if (wsPopup) { closeWsPopup(); return; }
  if (!workspaceBtnEl || !store) return;

  wsPopup = document.createElement('div');
  wsPopup.className = 'noodleos-ws-popup';

  const all = Doc.live(store.doc(), 'workspaces');
  for (const ws of all) {
    const row = document.createElement('div');
    row.className = 'noodleos-ws-popup-row';
    const item = document.createElement('button');
    item.className = 'noodleos-ws-popup-item' + (ws.id === activeWorkspaceId ? ' active' : '');
    item.textContent = ws.name;
    item.addEventListener('click', () => switchWorkspace(ws.id));
    row.appendChild(item);
    // Who's showing this workspace.
    const there = Presence.peers().filter(p => p.workspace === ws.id);
    if (there.length > 0) {
      const slot = document.createElement('span');
      slot.className = 'noodleos-ws-popup-presence';
      slot.append(...Presence.stack(there, whereabouts));
      row.appendChild(slot);
    }
    if (all.length > 1) {
      const del = document.createElement('button');
      del.className = 'noodleos-ws-popup-delete';
      del.title = tr('Delete "{name}"', { name: ws.name });
      del.setAttribute('aria-label', del.title);
      del.innerHTML = '<i class="bx bx-trash"></i>';
      del.addEventListener('click', (e) => { e.stopPropagation(); deleteWorkspace(ws.id); });
      row.appendChild(del);
    }
    wsPopup.appendChild(row);
  }

  const sep = document.createElement('div');
  sep.className = 'noodleos-ws-popup-sep';
  wsPopup.appendChild(sep);

  const newBtn = document.createElement('button');
  newBtn.className = 'noodleos-ws-popup-item noodleos-ws-popup-new';
  newBtn.innerHTML = `<i class="bx bx-plus"></i> New workspace`;
  newBtn.addEventListener('click', addWorkspace);
  wsPopup.appendChild(newBtn);

  const rect = workspaceBtnEl.getBoundingClientRect();
  wsPopup.style.left   = rect.left + 'px';
  wsPopup.style.bottom = (window.innerHeight - rect.top + 4) + 'px';

  document.body.appendChild(wsPopup);
}

function closeWsPopup(): void {
  wsPopup?.remove();
  wsPopup = null;
}

function renderWorkspaceLabel(): void {
  if (!workspaceBtnEl || !store) return;
  workspaceBtnEl.textContent = Doc.get(store.doc(), 'workspaces', activeWorkspaceId)?.name ?? '';
}

// ---------------------------------------------------------------------------
// Taskbar chips
// ---------------------------------------------------------------------------

function createChip(mw: ManagedWindow, id: string): void {
  if (!chipContainer) return;

  const chip = document.createElement('div');
  chip.className = 'noodleos-taskbar-chip';
  chip.dataset.windowId = id;

  const icon = document.createElement('i');
  icon.className = 'bx bx-window-alt';

  const label = document.createElement('span');
  label.textContent = mw.title;

  const closeBtn = document.createElement('button');
  closeBtn.className = 'noodleos-taskbar-chip-close';
  closeBtn.setAttribute('aria-label', tr('Close'));
  closeBtn.innerHTML = `<i class="bx bx-x"></i>`;
  closeBtn.addEventListener('click', (e) => {
    e.stopPropagation();
    mw.handle.close();
  });

  chip.appendChild(icon);
  chip.appendChild(label);
  chip.appendChild(closeBtn);

  chip.addEventListener('click', (e) => {
    if ((e.target as Element).closest('.noodleos-taskbar-chip-close')) return;
    if (mw.minimized) {
      restoreWindow(id);
    } else if (focusedWindowId === id) {
      minimizeWindow(id);
    } else {
      mw.handle.restore();  // bring to front without changing minimized state
    }
  });

  chipContainer.appendChild(chip);
  chipEls.set(id, chip);
  updateChip(id);
  NodeGraph.relayout();  // docked ports of the chips around it
}

function updateChip(id: string): void {
  const chip = chipEls.get(id);
  const mw   = windows.get(id);
  if (!chip || !mw) return;

  chip.classList.toggle('chip-minimized', mw.minimized);
  chip.classList.toggle('chip-active',    !mw.minimized && focusedWindowId === id);
}

function updateAllChips(): void {
  for (const id of chipEls.keys()) updateChip(id);
}

function refreshChips(): void {
  if (!chipContainer) return;
  chipContainer.innerHTML = '';
  chipEls.clear();
  for (const [id, mw] of windows) {
    if (mw.workspaceId === activeWorkspaceId) {
      createChip(mw, id);
    }
  }
  NodeGraph.relayout();
}

function removeChip(id: string): void {
  chipEls.get(id)?.remove();
  chipEls.delete(id);
  NodeGraph.relayout();  // the other chips moved
}
