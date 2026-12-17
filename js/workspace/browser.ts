/*
 * Runs workspace sync (sync.ts) in the browser.
 *
 * The state machine decides; this file only carries out its effects:
 *   save    merge into IndexedDB, in one transaction (atomic across tabs)
 *   post    BroadcastChannel to the other tabs
 *   push    PUT /workspace/state, then report the result; the answer is the
 *           server's merged doc, fed back in as a doc from the server
 *   beacon  the same with keepalive, nobody waits for it
 *   timer   setTimeout, then report
 *   render  hand the doc to whoever renders it
 * and turns what happens in the browser into events: the stored doc once
 * IndexedDB has loaded it, channel messages, pagehide, and (fed in by main.ts)
 * server events and pulls.
 */

import * as Sync from './sync.ts';
import * as Doc from './doc.ts';
import type { WorkspaceDoc } from './doc.ts';
import type { Edit, SyncEvent, SyncState, Effect } from './sync.ts';
import * as Client from '../client.js';
import * as Debug from '../debug.js';
import { uid } from '../uid.js';

const CHANNEL_NAME = 'noodleos-workspace';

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
  /** Delete this browser's stored doc (debug: start from scratch). */
  clearStorage(): Promise<void>;
}

/**
 * `docId` names the workspace document this page is on (the user's own
 * desktop, or a shared desktop's: the server says which, see
 * NoodleOS/Desktop.hs). Each is kept apart, here and between tabs: one
 * desktop's windows never merge into another's, e.g. after logging in as
 * someone else, or being put on a shared desktop. Empty without a login.
 */
export function start(docId = ''): WorkspaceStore {
  docKey = docId ? `doc:${docId}` : 'doc';
  const stateUrl = '/workspace/state' + (docId ? `?doc=${encodeURIComponent(docId)}` : '');
  const channel = new BroadcastChannel(docId ? `${CHANNEL_NAME}:${docId}` : CHANNEL_NAME);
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
      case 'save': void db.then(d => d && saveMerged(d, effect.doc)); break;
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
      const res = await Client.noodleosFetch(stateUrl, {
        method: 'PUT',
        headers: { 'Content-Type': 'application/json' },
        body: JSON.stringify(doc),
        keepalive: beacon,
      });
      // This desktop isn't the user's any more (they were moved to another
      // since the page loaded): load the one that is.
      if (res.status === 409 && !beacon) { location.reload(); return; }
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
      const res = await Client.noodleosFetch('/workspace/state');
      if (!res.ok) { Debug.logWorkspaceRecv(`error ${res.status}`); return; }
      const body = await res.json() as { state: unknown; doc?: string };
      if (body.doc !== undefined && body.doc !== docId) { location.reload(); return; }
      Debug.logWorkspaceRecv(body.state ? 'doc' : 'empty');
      dispatch({ kind: 'fromServer', doc: body.state });
    } catch (err) {
      Debug.logWorkspaceRecv(`exception: ${err}`);
    }
  }

  // Start empty; the stored doc arrives as `fromStorage` once IndexedDB has it.
  const db = openDb();
  const initial = Sync.init(`tab-${uid()}`, null);
  state = initial.state;
  channel.onmessage = (e: MessageEvent) => dispatch({ kind: 'fromTab', doc: e.data });
  window.addEventListener('pagehide', () => dispatch({ kind: 'flush' }));
  initial.effects.forEach(perform);  // tell the other tabs we're here (render: see onRender)
  void db.then(async d => {
    const { doc, legacy } = await loadStored(d);
    dispatch({ kind: 'fromStorage', doc });
    // Once the localStorage data of older versions is safely stored, drop it.
    if (d && legacy && await saveMerged(d, state.doc)) removeLegacy();
  });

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
    clearStorage: async () => {
      (await db)?.close();
      await new Promise<void>(resolve => {
        const req = indexedDB.deleteDatabase(DB_NAME);
        req.onsuccess = req.onerror = req.onblocked = () => resolve();
      });
    },
  };
}

// ---------------------------------------------------------------------------
// Storage: IndexedDB
//
// A save is one readwrite transaction that reads the stored doc, merges and
// writes it back. IndexedDB runs readwrite transactions on the same store one
// at a time, across tabs, so a save can never overwrite another tab's save.
// (localStorage, used before, had no such guarantee.)
// ---------------------------------------------------------------------------

const DB_NAME = 'noodleos';
const STORE = 'workspace';
/** Where this page's document is kept: 'doc', or 'doc:<id>' when it has an id (see start). */
let docKey = 'doc';
/** Where older versions kept the doc (v2, then v1). Merged in on load, then removed. */
const LEGACY_KEYS = ['noodleos-workspace', 'noodleos-project'];

/** The database, or null if IndexedDB is unavailable (then only tabs and the server keep the doc). */
function openDb(): Promise<IDBDatabase | null> {
  return new Promise(resolve => {
    try {
      const req = indexedDB.open(DB_NAME, 1);
      req.onupgradeneeded = () => req.result.createObjectStore(STORE);
      req.onsuccess = () => resolve(req.result);
      req.onerror = () => resolve(null);
    } catch {
      resolve(null);
    }
  });
}

/** Merge `doc` into the stored doc in one transaction. Resolves to whether it was written. */
function saveMerged(db: IDBDatabase, doc: WorkspaceDoc): Promise<boolean> {
  return new Promise(resolve => {
    try {
      const tx = db.transaction(STORE, 'readwrite');
      const store = tx.objectStore(STORE);
      const read = store.get(docKey);
      read.onsuccess = () => {
        const stored = Doc.parseDoc(read.result);
        store.put(stored ? Doc.mergeDocs(stored, doc) : doc, docKey);
      };
      tx.oncomplete = () => resolve(true);
      tx.onerror = tx.onabort = () => resolve(false);
    } catch {
      resolve(false);  // e.g. the database was closed by clearStorage
    }
  });
}

/** The stored doc, merged with whatever older versions left in localStorage. */
async function loadStored(db: IDBDatabase | null): Promise<{ doc: WorkspaceDoc | null; legacy: boolean }> {
  let doc = db ? Doc.parseDoc(await readDoc(db)) : null;
  let legacy = false;
  // What older versions left belongs to the desktop without an id only.
  for (const key of docKey === 'doc' ? LEGACY_KEYS : []) {
    const old = Doc.parseDoc(readLocal(key));
    if (!old) continue;
    legacy = true;
    doc = doc ? Doc.mergeDocs(doc, old) : old;
  }
  return { doc, legacy };
}

function readDoc(db: IDBDatabase): Promise<unknown> {
  return new Promise(resolve => {
    try {
      const read = db.transaction(STORE, 'readonly').objectStore(STORE).get(docKey);
      read.onsuccess = () => resolve(read.result ?? null);
      read.onerror = () => resolve(null);
    } catch {
      resolve(null);
    }
  });
}

function readLocal(key: string): unknown {
  try {
    const raw = localStorage.getItem(key);
    return raw ? JSON.parse(raw) : null;
  } catch {
    return null;
  }
}

function removeLegacy(): void {
  for (const key of LEGACY_KEYS) {
    try { localStorage.removeItem(key); } catch {}
  }
}
