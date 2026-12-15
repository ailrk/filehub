/*
 * Runs workspace sync (sync.ts) in the browser.
 *
 * The state machine decides; this file only carries out its effects:
 *   save    merge into localStorage (merge, not overwrite: see sync.ts)
 *   post    BroadcastChannel to the other tabs
 *   push    PUT /workspace/state, then report the result; the answer is the
 *           server's merged doc, fed back in as a doc from the server
 *   beacon  the same with keepalive, nobody waits for it
 *   timer   setTimeout, then report
 *   render  hand the doc to whoever renders it
 * and turns what happens in the browser into events: channel messages,
 * pagehide, and (fed in by main.ts) server events and pulls.
 */

import * as Sync from './sync.ts';
import * as Doc from './doc.ts';
import type { WorkspaceDoc } from './doc.ts';
import type { Edit, SyncEvent, SyncState, Effect } from './sync.ts';
import * as Client from '../client.js';
import * as Debug from '../debug.js';
import { uid } from '../uid.js';

const STORAGE_KEY = 'filehub-workspace';
/** Where the v1 format lived. Read once to migrate; never written. */
const V1_STORAGE_KEY = 'filehub-project';
const CHANNEL_NAME = 'filehub-workspace';

export interface WorkspaceStore {
  /** The current doc. */
  doc(): WorkspaceDoc;
  /** Change the doc. The edit gets a fresh stamp. */
  edit(edit: Edit): void;
  /** A doc the server sent (WorkspaceStateChanged). */
  fromServer(raw: unknown): void;
  /** Ask the server for its doc (on start and when the page becomes visible). */
  pull(): void;
  /** Logged out: stop everything. */
  suspend(): void;
  /** Called right away with the current doc, then with every new one. */
  onRender(cb: (doc: WorkspaceDoc) => void): void;
  /** Pushes are failing and being retried. */
  isOffline(): boolean;
  /** Called when isOffline() changes. */
  onStatus(cb: (offline: boolean) => void): void;
}

export function start(): WorkspaceStore {
  const channel = new BroadcastChannel(CHANNEL_NAME);
  const renderers: ((doc: WorkspaceDoc) => void)[] = [];
  const statusListeners: ((offline: boolean) => void)[] = [];
  let state: SyncState;
  let wasOffline = false;

  const dispatch = (event: SyncEvent) => {
    const result = Sync.step(state, event);
    state = result.state;
    result.effects.forEach(perform);
    const offline = Sync.isOffline(state);
    if (offline !== wasOffline) {
      wasOffline = offline;
      statusListeners.forEach(cb => cb(offline));
    }
  };

  function perform(effect: Effect): void {
    switch (effect.kind) {
      case 'save': saveMerged(effect.doc); break;
      case 'post': channel.postMessage(effect.doc); break;
      case 'push': push(effect.doc, false); break;
      case 'beacon': push(effect.doc, true); break;
      case 'timer': setTimeout(() => dispatch({ kind: 'timer' }), effect.ms); break;
      case 'render': renderers.forEach(cb => cb(effect.doc)); break;
    }
  }

  async function push(doc: WorkspaceDoc, beacon: boolean): Promise<void> {
    let ok = false;
    let merged: unknown = undefined;
    try {
      const res = await Client.filehubFetch('/workspace/state', {
        method: 'PUT',
        headers: { 'Content-Type': 'application/json' },
        body: JSON.stringify(doc),
        keepalive: beacon,
      });
      ok = res.ok;
      if (ok && !beacon) merged = ((await res.json()) as { state?: unknown }).state;
      Debug.logWorkspaceSend(ok ? 'ok' : `error ${res.status}`);
    } catch (err) {
      Debug.logWorkspaceSend(`exception: ${err}`);
    }
    if (beacon) return;
    dispatch({ kind: 'pushed', ok });
    if (merged !== undefined) dispatch({ kind: 'fromServer', doc: merged });
  }

  async function pull(): Promise<void> {
    try {
      const res = await Client.filehubFetch('/workspace/state');
      if (!res.ok) { Debug.logWorkspaceRecv(`error ${res.status}`); return; }
      const body = await res.json() as { state: unknown };
      Debug.logWorkspaceRecv(body.state ? 'doc' : 'empty');
      dispatch({ kind: 'fromServer', doc: body.state });
    } catch (err) {
      Debug.logWorkspaceRecv(`exception: ${err}`);
    }
  }

  const initial = Sync.init(`tab-${uid()}`, loadStored());
  state = initial.state;
  channel.onmessage = (e: MessageEvent) => dispatch({ kind: 'fromTab', doc: e.data });
  window.addEventListener('pagehide', () => dispatch({ kind: 'flush' }));
  initial.effects.forEach(perform);  // tell the other tabs we're here (render: see onRender)

  return {
    doc: () => state.doc,
    edit: edit => dispatch({ kind: 'edit', edit, now: Date.now() }),
    fromServer: raw => { Debug.logWorkspaceEvent('doc'); dispatch({ kind: 'fromServer', doc: raw }); },
    pull: () => { void pull(); },
    suspend: () => { dispatch({ kind: 'suspend' }); channel.close(); },
    onRender: cb => {
      renderers.push(cb);
      cb(state.doc);
    },
    isOffline: () => Sync.isOffline(state),
    onStatus: cb => { statusListeners.push(cb); },
  };
}

// ---------------------------------------------------------------------------
// localStorage
// ---------------------------------------------------------------------------

function readKey(key: string): unknown {
  try {
    const raw = localStorage.getItem(key);
    return raw ? JSON.parse(raw) : null;
  } catch {
    return null;
  }
}

function loadStored(): unknown {
  return readKey(STORAGE_KEY) ?? readKey(V1_STORAGE_KEY);
}

/** Merge into what is stored, so a write never loses another tab's edits. */
function saveMerged(doc: WorkspaceDoc): void {
  const stored = Doc.parseDoc(readKey(STORAGE_KEY));
  const merged = stored ? Doc.mergeDocs(stored, doc) : doc;
  try {
    localStorage.setItem(STORAGE_KEY, JSON.stringify(merged));
  } catch {
    // Full or unavailable: the other tabs and the server still have it.
  }
}
