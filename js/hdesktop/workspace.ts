/*
 * Workspace manager — owns WorkspaceState (home slots + windows + cables).
 * Renders and updates the taskbar. WorkspaceState is designed to be
 * serialized to a file for save/load without server involvement.
 */

declare var htmx: any;

import { createWindow, WindowHandle, WindowOptions } from '../widget.js';
import * as NodeGraph from './nodeGraph.js';
import { uid } from '../uid.js';

// ---------------------------------------------------------------------------
// Types
// ---------------------------------------------------------------------------

export interface WindowSaveState {
  id: string;
  pluginName: string;
  title: string;
  workspaceId: string;
  minimized: boolean;
  x: number; y: number;
  width: number; height: number;
  updatedAt: number;
  pluginState?: unknown;
}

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
  updatedAt: number;
}

export interface HomeSaveState {
  id: string;
  name: string;
  hLinks: HLink[];
  updatedAt: number;
}

export interface CableSaveState {
  fromWindowId: string;
  toWindowId:   string;
  toPortName:   string;
  updatedAt:    number;
}

export interface WorkspaceState {
  version: number;
  workspaces: HomeSaveState[];
  windows: WindowSaveState[];
  cables: CableSaveState[];
}

export const WORKSPACE_STATE_VERSION = 1;

interface ManagedWindow {
  handle: WindowHandle;
  pluginName: string;
  title: string;
  workspaceId: string;
  minimized: boolean;
  updatedAt: number;
  transient: boolean;
  pluginState?: unknown;
}

interface Workspace {
  id: string;
  name: string;
  hLinks: Map<string, HLink>;
  updatedAt: number;
}

// ---------------------------------------------------------------------------
// State
// ---------------------------------------------------------------------------

const workspaces      = new Map<string, Workspace>();
const workspaceLayers = new Map<string, HTMLElement>();
const windows         = new Map<string, ManagedWindow>();
const chipEls         = new Map<string, HTMLElement>();
let activeWorkspaceId = '';
let focusedWindowId: string | null = null;
const switchListeners: Array<() => void> = [];

const _pluginStateListeners: Array<(windowId: string, pluginName: string, state: unknown) => void> = [];

let chipContainer: HTMLElement | null = null;
let workspaceBtnEl: HTMLElement | null = null;
let wsPopup: HTMLElement | null = null;
let _pendingRestore: { windows: WindowSaveState[]; cables: CableSaveState[] } | null = null;
let _suppressSave = false;
// Set once the session is gone: stop persisting, broadcasting and applying
// state, so a logged-out page can't overwrite what other tabs / the server hold.
let _syncSuspended = false;
let _forceWorkspaceId: string | null = null;
let _lastSavedHash = 0;
let _lastServerVersion = 0;
const _channel = new BroadcastChannel('filehub-state');
const _stateChangeListeners: Array<(s: WorkspaceState) => void> = [];
let _pushCallback: ((s: WorkspaceState) => void) | null = null;

// ---------------------------------------------------------------------------
// Persistence
// ---------------------------------------------------------------------------

const STORAGE_KEY = 'filehub-project';

function fnv1a(s: string): number {
  let h = 2166136261;
  for (let i = 0; i < s.length; i++) {
    h ^= s.charCodeAt(i);
    h = Math.imul(h, 16777619) >>> 0;
  }
  return h;
}

function serializeState(): WorkspaceState {
  return {
    version: WORKSPACE_STATE_VERSION,
    workspaces: Array.from(workspaces.values()).map(ws => ({
      id:        ws.id,
      name:      ws.name,
      updatedAt: ws.updatedAt,
      hLinks:    Array.from(ws.hLinks.values()),
    })),
    windows: Array.from(windows.entries()).flatMap(([id, mw]) => {
      if (mw.transient) return [];
      try {
        const root = mw.handle.root;
        return [{
          id,
          pluginName:  mw.pluginName,
          title:       mw.title,
          workspaceId: mw.workspaceId,
          minimized:   mw.minimized,
          updatedAt:   mw.updatedAt,
          x:           parseInt(root.style.left)   || 0,
          y:           parseInt(root.style.top)    || 0,
          width:       parseInt(root.style.width)  || 400,
          height:      parseInt(root.style.height) || 300,
          pluginState: mw.pluginState,
        }];
      } catch { return []; }
    }),
    cables: NodeGraph.getCablesState(),
  };
}

function saveState(): void {
  if (_suppressSave || _syncSuspended) return;
  try {
    const state = serializeState();
    const json  = JSON.stringify(state);
    const hash  = fnv1a(json);
    if (hash === _lastSavedHash) return;
    _lastSavedHash = hash;
    localStorage.setItem(STORAGE_KEY, json);
    _channel.postMessage(state);
    _pushCallback?.(state);
  } catch {}
}

export function onStatePersisted(cb: (s: WorkspaceState) => void): void { _pushCallback = cb; }
export function onWindowPluginStateChanged(cb: (windowId: string, pluginName: string, state: unknown) => void): void {
  _pluginStateListeners.push(cb);
}
export function setWindowPluginState(id: string, state: unknown): void {
  const mw = windows.get(id);
  if (!mw) return;
  mw.pluginState = state;
  mw.updatedAt = Date.now();
  saveState();
}
export function getLastServerVersion(): number { return _lastServerVersion; }
export function setLastServerVersion(v: number): void { _lastServerVersion = v; }

export function suspendSync(): void {
  _syncSuspended = true;
  _channel.close();
}

export function beginBatchRestore(): void { _suppressSave = true; }
export function setRestoreWorkspaceId(id: string | null): void { _forceWorkspaceId = id; }
export function commitBatchRestore(): void { _suppressSave = false; applyVisibility(); saveState(); }
export function getActiveWorkspaceId(): string { return activeWorkspaceId; }

function ensureWorkspaceLayer(wsId: string): HTMLElement {
  const existing = workspaceLayers.get(wsId);
  if (existing) return existing;
  const layer = document.createElement('div');
  layer.className = 'filehub-workspace-layer';
  document.body.appendChild(layer);
  workspaceLayers.set(wsId, layer);
  return layer;
}

function applyVisibility(): void {
  for (const [wsId, layer] of workspaceLayers) {
    layer.style.display = wsId === activeWorkspaceId ? '' : 'none';
  }
  for (const [id, mw] of windows) {
    NodeGraph.onWindowVisible(id, mw.workspaceId === activeWorkspaceId && !mw.minimized);
  }
}

function loadState(): WorkspaceState | null {
  try {
    const raw = localStorage.getItem(STORAGE_KEY);
    if (!raw) return null;
    const state = JSON.parse(raw) as WorkspaceState;
    if (state.version !== WORKSPACE_STATE_VERSION) return null;
    _lastSavedHash = fnv1a(raw);
    return state;
  } catch {
    return null;
  }
}

const SESSION_WS_KEY = 'filehub-active-ws';

function restoreState(state: WorkspaceState): void {
  for (const wsSave of state.workspaces) {
    const ws: Workspace = {
      id:        wsSave.id,
      name:      wsSave.name,
      updatedAt: wsSave.updatedAt ?? 0,
      hLinks:    new Map(wsSave.hLinks.map(h => [h.id, { ...h, updatedAt: h.updatedAt ?? 0 }])),
    };
    workspaces.set(ws.id, ws);
  }
  const fromSession = sessionStorage.getItem(SESSION_WS_KEY);
  activeWorkspaceId = (fromSession && workspaces.has(fromSession))
    ? fromSession
    : state.workspaces[0]?.id ?? '';
}

// ---------------------------------------------------------------------------
// Init
// ---------------------------------------------------------------------------

export function init(): void {
  NodeGraph.onCableChangedListener(saveState);
  const saved = loadState();
  if (saved && saved.workspaces.length > 0) {
    restoreState(saved);
    if (saved.windows.length > 0 || (saved.cables?.length ?? 0) > 0) {
      _pendingRestore = { windows: saved.windows, cables: saved.cables ?? [] };
    }
  } else {
    const ws = addWorkspace('Workspace 1');
    ws.updatedAt = 0;  // provisional — replaced when remote state arrives
    activeWorkspaceId = ws.id;
    sessionStorage.setItem(SESSION_WS_KEY, activeWorkspaceId);
  }

  const taskbar = document.createElement('div');
  taskbar.id = 'filehub-taskbar';

  workspaceBtnEl = document.createElement('button');
  workspaceBtnEl.id = 'filehub-workspace-btn';
  workspaceBtnEl.className = 'filehub-workspace-btn';
  renderWorkspaceLabel();
  workspaceBtnEl.addEventListener('click', toggleWsPopup);

  chipContainer = document.createElement('div');
  chipContainer.className = 'filehub-taskbar-chips';

  taskbar.appendChild(workspaceBtnEl);
  taskbar.appendChild(chipContainer);
  taskbar.appendChild(makeTaskbarPanel());
  document.body.appendChild(taskbar);
  document.body.classList.add('has-taskbar');

  for (const ws of workspaces.values()) ensureWorkspaceLayer(ws.id);
  applyVisibility();

  document.addEventListener('click', (e) => {
    if (wsPopup && !wsPopup.contains(e.target as Node) &&
        !workspaceBtnEl!.contains(e.target as Node)) {
      closeWsPopup();
    }
  });

  _channel.onmessage = (e: MessageEvent<WorkspaceState>) => {
    if (_syncSuspended) return;
    const json = JSON.stringify(e.data);
    const hash = fnv1a(json);
    if (hash === _lastSavedHash) return;
    _lastSavedHash = hash;
    try { localStorage.setItem(STORAGE_KEY, json); } catch {}
    for (const cb of _stateChangeListeners) cb(e.data);
  };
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

function makeTaskbarPanel(): HTMLElement {
  const panel = document.createElement('div');
  panel.id = 'filehub-taskbar-panel';
  panel.className = 'filehub-taskbar-panel';

  const lockOverlay = makeWorkspaceLockOverlay();

  const minAllBtn = document.createElement('button');
  minAllBtn.className = 'filehub-taskbar-panel-btn tooltip';
  minAllBtn.setAttribute('data-tooltip', 'Minimize all windows');
  minAllBtn.innerHTML = '<i class="bx bx-windows"></i>';
  minAllBtn.addEventListener('click', () => toggleMinimizeAllWindows());
  panel.appendChild(minAllBtn);

  const lockBtn = document.createElement('button');
  lockBtn.className = 'filehub-taskbar-panel-btn tooltip';
  lockBtn.setAttribute('data-tooltip', 'Lock workspace');
  lockBtn.innerHTML = '<i class="bx bx-lock-open-alt"></i>';
  lockBtn.addEventListener('click', () => {
    const locked = document.body.classList.toggle('workspace-locked');
    lockBtn.setAttribute('data-tooltip', locked ? 'Unlock workspace' : 'Lock workspace');
    lockBtn.innerHTML = locked
      ? '<i class="bx bx-lock-alt"></i>'
      : '<i class="bx bx-lock-open-alt"></i>';
    lockOverlay; // referenced to keep alive; visibility controlled by CSS
  });
  panel.appendChild(lockBtn);

  const settingsBtn = document.createElement('button');
  settingsBtn.className = 'filehub-taskbar-panel-btn tooltip';
  settingsBtn.setAttribute('data-tooltip', 'Settings');
  settingsBtn.setAttribute('hx-get', '/settings');
  settingsBtn.setAttribute('hx-target', 'body');
  settingsBtn.setAttribute('hx-swap', 'beforeend');
  settingsBtn.innerHTML = '<i class="bx bx-cog"></i>';
  panel.appendChild(settingsBtn);

  if ((document.body as HTMLElement & { dataset: DOMStringMap }).dataset.debug) {
    const debugBtn = document.createElement('button');
    debugBtn.className = 'filehub-taskbar-panel-btn tooltip';
    debugBtn.setAttribute('data-tooltip', 'Debug window');
    debugBtn.setAttribute('data-action', 'debug-window');
    debugBtn.innerHTML = '<i class="bx bx-bug-alt"></i>';
    panel.appendChild(debugBtn);
  }

  htmx.process(panel);
  return panel;
}

// ---------------------------------------------------------------------------
// Workspace management
// ---------------------------------------------------------------------------

function addWorkspace(name: string): Workspace {
  const id = uid();
  const ws: Workspace = { id, name, updatedAt: Date.now(), hLinks: new Map() };
  workspaces.set(id, ws);
  if (chipContainer) ensureWorkspaceLayer(id);  // DOM ready after init
  return ws;
}

function switchWorkspace(toId: string): void {
  if (toId === activeWorkspaceId) return;
  activeWorkspaceId = toId;
  sessionStorage.setItem(SESSION_WS_KEY, toId);
  applyVisibility();
  focusedWindowId = null;
  refreshChips();
  renderWorkspaceLabel();
  closeWsPopup();
  for (const cb of switchListeners) cb();
  saveState();
}

// ---------------------------------------------------------------------------
// Workspace popup
// ---------------------------------------------------------------------------

function toggleWsPopup(): void {
  if (wsPopup) { closeWsPopup(); return; }
  if (!workspaceBtnEl) return;

  wsPopup = document.createElement('div');
  wsPopup.className = 'filehub-ws-popup';

  for (const ws of workspaces.values()) {
    const item = document.createElement('button');
    item.className = 'filehub-ws-popup-item' + (ws.id === activeWorkspaceId ? ' active' : '');
    item.textContent = ws.name;
    item.addEventListener('click', () => switchWorkspace(ws.id));
    wsPopup.appendChild(item);
  }

  const sep = document.createElement('div');
  sep.className = 'filehub-ws-popup-sep';
  wsPopup.appendChild(sep);

  const newBtn = document.createElement('button');
  newBtn.className = 'filehub-ws-popup-item filehub-ws-popup-new';
  newBtn.innerHTML = `<i class="bx bx-plus"></i> New workspace`;
  newBtn.addEventListener('click', () => {
    const ws = addWorkspace('Workspace ' + (workspaces.size + 1));
    switchWorkspace(ws.id);
  });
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
  if (!workspaceBtnEl) return;
  const ws = workspaces.get(activeWorkspaceId);
  workspaceBtnEl.textContent = ws?.name ?? '';
}

// ---------------------------------------------------------------------------
// HLink operations
// ---------------------------------------------------------------------------

export function addHLink(
  targetId: string, path: string, clientPath: string,
  mime: string, icon: string, mtime: string, atime: string, size: string,
  label: string | null
): HLink {
  const ws = workspaces.get(activeWorkspaceId);
  if (!ws) throw new Error('no active workspace');
  const id = uid();
  const hLink: HLink = {
    id, targetId,
    path, clientPath, mime, icon, mtime, atime, size, label,
    x: 80, y: 80,
    updatedAt: Date.now()
  };
  ws.hLinks.set(id, hLink);
  saveState();
  return hLink;
}

export function removeHLink(id: string): void {
  workspaces.get(activeWorkspaceId)?.hLinks.delete(id);
  saveState();
}

export function moveHLink(id: string, x: number, y: number): void {
  const hLink = workspaces.get(activeWorkspaceId)?.hLinks.get(id);
  if (hLink) { hLink.x = x; hLink.y = y; hLink.updatedAt = Date.now(); saveState(); }
}

export function relabelHLink(id: string, label: string | null): void {
  const hLink = workspaces.get(activeWorkspaceId)?.hLinks.get(id);
  if (hLink) { hLink.label = label; hLink.updatedAt = Date.now(); saveState(); }
}

export function getHLinks(): HLink[] {
  return Array.from(workspaces.get(activeWorkspaceId)?.hLinks.values() ?? []);
}

export function addSwitchListener(cb: () => void): void {
  switchListeners.push(cb);
}

export function takePendingRestore(): { windows: WindowSaveState[]; cables: CableSaveState[] } | null {
  const v = _pendingRestore;
  _pendingRestore = null;
  return v;
}

export function onExternalStateChange(cb: (s: WorkspaceState) => void): void {
  _stateChangeListeners.push(cb);
}

export function peekStoredState(): WorkspaceState | null {
  return loadState();
}

function _mergeWindowState(id: string, mw: ManagedWindow, save: WindowSaveState): void {
  mw.updatedAt = save.updatedAt ?? 0;
  const root = mw.handle.root;
  root.style.left   = save.x + 'px';
  root.style.top    = save.y + 'px';
  root.style.width  = save.width + 'px';
  root.style.height = save.height + 'px';
  root.dispatchEvent(new CustomEvent('filehub:windowmoved'));
  if (mw.minimized !== save.minimized) {
    mw.minimized = save.minimized;
    root.style.display = save.minimized ? 'none' : '';
    if (!save.minimized) {
      void root.offsetWidth;
      root.dispatchEvent(new CustomEvent('filehub:windowmoved'));
    }
    NodeGraph.onWindowVisible(id, !save.minimized && mw.workspaceId === activeWorkspaceId);
    updateChip(id);
  }
}

export function applyExternalData(state: WorkspaceState): void {
  // Drop provisional workspaces (updatedAt === 0, never interacted with) when
  // the remote state has real ones. Prevents duplicate "Workspace 1" on a fresh device.
  const hasRealWorkspaces = state.workspaces.some(ws => (ws.updatedAt ?? 0) > 0);
  if (hasRealWorkspaces) {
    for (const [id, ws] of workspaces) {
      if (ws.updatedAt === 0) {
        workspaces.delete(id);
        const layer = workspaceLayers.get(id);
        if (layer) { layer.remove(); workspaceLayers.delete(id); }
      }
    }
    if (!workspaces.has(activeWorkspaceId)) activeWorkspaceId = '';
  }

  for (const wsSave of state.workspaces) {
    const incomingTs = wsSave.updatedAt ?? 0;
    const existing = workspaces.get(wsSave.id);
    if (!existing) {
      workspaces.set(wsSave.id, {
        id: wsSave.id,
        name: wsSave.name,
        updatedAt: incomingTs,
        hLinks: new Map(wsSave.hLinks.map(h => [h.id, { ...h, updatedAt: h.updatedAt ?? 0 }])),
      });
      ensureWorkspaceLayer(wsSave.id);
    } else {
      if (incomingTs >= existing.updatedAt) {
        existing.name      = wsSave.name;
        existing.updatedAt = incomingTs;
      }
      for (const lnk of wsSave.hLinks) {
        const local = existing.hLinks.get(lnk.id);
        if (!local || (lnk.updatedAt ?? 0) >= local.updatedAt) {
          existing.hLinks.set(lnk.id, { ...lnk, updatedAt: lnk.updatedAt ?? 0 });
        }
      }
    }
  }

  // If the active workspace was provisional and got dropped, switch to first real one
  if (!workspaces.has(activeWorkspaceId) && workspaces.size > 0) {
    activeWorkspaceId = workspaces.keys().next().value!;
    sessionStorage.setItem(SESSION_WS_KEY, activeWorkspaceId);
    applyVisibility();
    renderWorkspaceLabel();
  }

  for (const winSave of state.windows) {
    const mw = windows.get(winSave.id);
    if (!mw) continue;
    if ((winSave.updatedAt ?? 0) >= mw.updatedAt) {
      const prevPluginState = JSON.stringify(mw.pluginState);
      _mergeWindowState(winSave.id, mw, winSave);
      if (winSave.pluginState !== undefined) {
        mw.pluginState = winSave.pluginState;
        if (JSON.stringify(winSave.pluginState) !== prevPluginState) {
          for (const cb of _pluginStateListeners) cb(winSave.id, mw.pluginName, winSave.pluginState);
        }
      }
    }
  }
}

export interface WindowInfo {
  pluginName:  string;
  title:       string;
  workspaceId: string;
  minimized:   boolean;
  updatedAt:   number;
  handle:      WindowHandle;
  pluginState?: unknown;
}

export function getWindowIds(): string[] {
  return [...windows.keys()];
}

export function getWindowInfo(id: string): WindowInfo | undefined {
  const mw = windows.get(id);
  if (!mw) return undefined;
  return {
    pluginName:  mw.pluginName,
    title:       mw.title,
    workspaceId: mw.workspaceId,
    minimized:   mw.minimized,
    updatedAt:   mw.updatedAt,
    handle:      mw.handle,
    pluginState: mw.pluginState,
  };
}

export function closeWindowNow(id: string): void {
  const mw = windows.get(id);
  if (!mw) return;
  mw.handle.root.style.display = 'none';  // bypass onMinimize; close() fires synchronously
  mw.handle.close();
}


// ---------------------------------------------------------------------------
// Window management
// ---------------------------------------------------------------------------

function minimizeWindow(id: string): void {
  const mw = windows.get(id);
  if (!mw || mw.minimized) return;
  mw.minimized = true;
  mw.updatedAt = Date.now();
  mw.handle.root.style.display = 'none';
  if (focusedWindowId === id) focusedWindowId = null;
  NodeGraph.onWindowVisible(id, false);
  updateChip(id);
  saveState();
}

function restoreWindow(id: string): void {
  const mw = windows.get(id);
  if (!mw || !mw.minimized) return;
  mw.minimized = false;
  mw.updatedAt = Date.now();
  NodeGraph.onWindowVisible(id, mw.workspaceId === activeWorkspaceId);
  mw.handle.restore();  // display='', bringToFront, fires onFocus(→focusedWindowId+chips), windowmoved
  saveState();
}

export function toggleMinimizeAllWindows(): void {
  const active = [...windows.values()].filter(mw => mw.workspaceId === activeWorkspaceId);
  const allMinimized = active.length > 0 && active.every(mw => mw.minimized);
  if (allMinimized) {
    active.forEach(mw => restoreWindow(mw.handle.id));
  } else {
    active.forEach(mw => minimizeWindow(mw.handle.id));
  }
}

export function openWindow(pluginName: string, opts: WindowOptions = {}): WindowHandle {
  if (!chipContainer) {
    return createWindow(opts);
  }

  const workspaceId = _forceWorkspaceId ?? activeWorkspaceId;
  const layer = ensureWorkspaceLayer(workspaceId);
  const handle = createWindow({ ...opts, container: layer });
  const id = handle.id;

  const mw: ManagedWindow = {
    handle,
    pluginName,
    title: opts.title ?? pluginName,
    workspaceId,
    minimized: false,
    updatedAt: Date.now(),
    transient: opts.transient ?? false,
  };
  windows.set(id, mw);

  handle.onFocus   = () => { focusedWindowId = id; updateAllChips(); };
  handle.onMinimize = () => minimizeWindow(id);
  handle.onClose   = () => {
    windows.delete(id);
    removeChip(id);
    if (focusedWindowId === id) focusedWindowId = null;
    NodeGraph.onWindowClosed(id);
    saveState();
  };

  if (NodeGraph.hasPending(pluginName)) {
    NodeGraph.onWindowCreated(id, handle.root, pluginName);
  }

  const saveGeometry = () => { mw.updatedAt = Date.now(); saveState(); };
  handle.root.addEventListener('filehub:windowdragend', saveGeometry);
  handle.root.addEventListener('mouseup',               saveGeometry, true);
  handle.root.addEventListener('filehub:windowshown',   saveGeometry, { once: true });

  if (workspaceId === activeWorkspaceId) {
    createChip(mw, id);
  }

  return handle;
}

// ---------------------------------------------------------------------------
// Taskbar chips
// ---------------------------------------------------------------------------

function createChip(mw: ManagedWindow, id: string): void {
  if (!chipContainer) return;

  const chip = document.createElement('div');
  chip.className = 'filehub-taskbar-chip';
  chip.dataset.windowId = id;

  const icon = document.createElement('i');
  icon.className = 'bx bx-window-alt';

  const label = document.createElement('span');
  label.textContent = mw.title;

  const closeBtn = document.createElement('button');
  closeBtn.className = 'filehub-taskbar-chip-close';
  closeBtn.setAttribute('aria-label', 'Close');
  closeBtn.innerHTML = `<i class="bx bx-x"></i>`;
  closeBtn.addEventListener('click', (e) => {
    e.stopPropagation();
    mw.handle.close();
  });

  chip.appendChild(icon);
  chip.appendChild(label);
  chip.appendChild(closeBtn);

  chip.addEventListener('click', (e) => {
    if ((e.target as Element).closest('.filehub-taskbar-chip-close')) return;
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
}

function removeChip(id: string): void {
  chipEls.get(id)?.remove();
  chipEls.delete(id);
}
