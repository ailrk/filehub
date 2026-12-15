/*
 * Workspace sync, as a pure state machine.
 *
 * `step(state, event)` decides what should happen when something happens (a
 * local edit, a doc from another tab or the server, a push finishing) and
 * returns the new state plus a list of effects. The browser shell
 * (workspace/browser.ts) carries the effects out and feeds results back in as
 * events. Pure, so test/sync.test.ts can run several browsers, tabs and a server
 * in memory and check that they all end up with the same doc.
 *
 * Rules
 *   Local edit   stamp it; save; post to the other tabs; push to the server soon.
 *   Incoming doc from another tab, the server, or this browser's storage
 *                (which loads asynchronously, after start): merge it in.
 *                - our doc changed: save and render, and post it to the other tabs.
 *                  Even if it came from a tab: that tab only reached the tabs open
 *                  when it posted, and one opened since may have nothing else to
 *                  learn it from (its storage load can miss a lost write). Tabs
 *                  that have it already ignore the copy. Unless it came from the
 *                  server, it may be news to the server (e.g. edits stored by a
 *                  tab that closed before pushing), so push.
 *                - the sender lacks something we have: tell it (tab: post, server:
 *                  push). Storage only lacks something after a lost write, and
 *                  heals by itself: other tabs answer a new tab's hello, and the
 *                  new tab saves what it learns.
 *   Pushing      at most one push in flight and one timer pending. Edits made
 *                during a push go out after it. A failed push is retried with
 *                backoff, 1 s doubling up to 30 s.
 *   Flush        the page may be going away (pagehide): save once more and, if
 *                the server may lack something, send a beacon: a push nobody
 *                waits for. State is unchanged, so a page restored from the
 *                back/forward cache just carries on.
 *
 * Storage and the server only ever receive merged docs, and the shell merges
 * into storage rather than overwriting, so a doc never moves backwards.
 */

import * as Doc from './doc.ts';
import type { Clock, Stamp, WorkspaceDoc } from './doc.ts';

/** A change to the doc. Gets a fresh stamp; see doc.ts create/update/remove. */
export type Edit = (doc: WorkspaceDoc, stamp: Stamp) => WorkspaceDoc;

export interface SyncState {
  readonly doc: WorkspaceDoc;
  readonly clock: Clock;
  /** The server may lack something in `doc`. */
  readonly needsPush: boolean;
  readonly pushInFlight: boolean;
  readonly timerPending: boolean;
  /** Delay before retrying a failed push; 0 while pushes succeed. */
  readonly retryMs: number;
  /** Logged out: ignore everything. */
  readonly suspended: boolean;
}

export type SyncEvent =
  | { kind: 'edit'; edit: Edit; now: number }
  | { kind: 'fromTab'; doc: unknown }
  | { kind: 'fromServer'; doc: unknown }   // null: the server has nothing yet
  | { kind: 'fromStorage'; doc: unknown }  // null: nothing stored yet
  | { kind: 'timer' }
  | { kind: 'pushed'; ok: boolean }
  | { kind: 'flush' }
  | { kind: 'suspend' };

export type Effect =
  | { kind: 'save'; doc: WorkspaceDoc }    // merge into this browser's storage, atomically
  | { kind: 'post'; doc: WorkspaceDoc }    // send to the other tabs
  | { kind: 'push'; doc: WorkspaceDoc }    // send to the server, then report 'pushed'
  | { kind: 'beacon'; doc: WorkspaceDoc }  // send to the server, don't report back
  | { kind: 'timer'; ms: number }          // report 'timer' after ms
  | { kind: 'render'; doc: WorkspaceDoc }; // the doc changed: update the screen

export const PUSH_DELAY_MS = 300;
export const RETRY_MIN_MS = 1000;
export const RETRY_MAX_MS = 30_000;

export interface Step { state: SyncState; effects: Effect[] }

/** Start a tab from what this browser has stored. Other tabs reply with anything we lack. */
export function init(replica: string, stored: unknown): Step {
  const doc = Doc.mergeDocs(Doc.emptyDoc(), Doc.parseDoc(stored) ?? Doc.emptyDoc());
  const state: SyncState = {
    doc,
    clock: Doc.observe(Doc.newClock(replica), doc),
    needsPush: false,
    pushInFlight: false,
    timerPending: false,
    retryMs: 0,
    suspended: false,
  };
  return { state, effects: [{ kind: 'render', doc }, { kind: 'post', doc }] };
}

export function step(state: SyncState, event: SyncEvent): Step {
  if (state.suspended) return { state, effects: [] };
  switch (event.kind) {
    case 'edit': return onEdit(state, event.edit, event.now);
    case 'fromTab': return onIncoming(state, Doc.parseDoc(event.doc), 'tab');
    case 'fromServer': return onIncoming(state, Doc.parseDoc(event.doc) ?? Doc.emptyDoc(), 'server');
    case 'fromStorage': return onIncoming(state, Doc.parseDoc(event.doc) ?? Doc.emptyDoc(), 'storage');
    case 'timer': return onTimer(state);
    case 'pushed': return onPushed(state, event.ok);
    case 'flush': return onFlush(state);
    case 'suspend': return { state: { ...state, suspended: true }, effects: [] };
  }
}

/** Retrying after failed pushes. */
export const isOffline = (state: SyncState): boolean => state.retryMs > 0;

// ---------------------------------------------------------------------------

function onEdit(state: SyncState, edit: Edit, now: number): Step {
  const { clock, stamp } = Doc.tick(state.clock, now);
  const doc = edit(state.doc, stamp);
  if (Doc.sameDoc(doc, state.doc)) return { state: { ...state, clock }, effects: [] };
  const effects: Effect[] = [{ kind: 'save', doc }, { kind: 'post', doc }, { kind: 'render', doc }];
  return schedulePush({ ...state, doc, clock, needsPush: true }, effects);
}

function onIncoming(state: SyncState, incoming: WorkspaceDoc | null, from: 'tab' | 'server' | 'storage'): Step {
  if (!incoming) return { state, effects: [] };
  const doc = Doc.mergeDocs(state.doc, incoming);
  const clock = Doc.observe(state.clock, incoming);
  const changed = !Doc.sameDoc(doc, state.doc);
  const senderBehind = !Doc.sameDoc(doc, incoming);

  const effects: Effect[] = [];
  let needsPush = state.needsPush;
  if (changed) {
    effects.push({ kind: 'save', doc }, { kind: 'render', doc }, { kind: 'post', doc });
    if (from !== 'server') needsPush = true;
  }
  if (senderBehind) {
    if (from === 'tab' && !changed) effects.push({ kind: 'post', doc });
    if (from === 'server') needsPush = true;
  }
  return schedulePush({ ...state, doc, clock, needsPush }, effects);
}

function onTimer(state: SyncState): Step {
  const s = { ...state, timerPending: false };
  if (!s.needsPush || s.pushInFlight) return { state: s, effects: [] };
  return {
    state: { ...s, needsPush: false, pushInFlight: true },
    effects: [{ kind: 'push', doc: s.doc }],
  };
}

function onPushed(state: SyncState, ok: boolean): Step {
  const s: SyncState = ok
    ? { ...state, pushInFlight: false, retryMs: 0 }
    : {
        ...state,
        pushInFlight: false,
        needsPush: true,
        retryMs: Math.min(state.retryMs === 0 ? RETRY_MIN_MS : state.retryMs * 2, RETRY_MAX_MS),
      };
  return schedulePush(s, []);
}

function onFlush(state: SyncState): Step {
  const effects: Effect[] = [{ kind: 'save', doc: state.doc }];
  if (state.needsPush || state.pushInFlight) effects.push({ kind: 'beacon', doc: state.doc });
  return { state, effects };
}

/** Start the push timer if a push is due and nothing is already under way. */
function schedulePush(state: SyncState, effects: Effect[]): Step {
  if (!state.needsPush || state.pushInFlight || state.timerPending) return { state, effects };
  return {
    state: { ...state, timerPending: true },
    effects: [...effects, { kind: 'timer', ms: state.retryMs || PUSH_DELAY_MS }],
  };
}
