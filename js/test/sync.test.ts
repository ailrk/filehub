/*
 * Tests for workspace/sync.ts: the sync rules, run over a simulated world.
 *
 * World: two browsers (devices), each with its own storage (IndexedDB: saves
 * merge atomically, loading is asynchronous), cross-tab channel and 1-3 tabs, plus a server that behaves like the real one: it merges each
 * push into its doc, answers the sender with the merged doc, and relays it to
 * the user's other sessions (never to the sender's own browser).
 *
 * Random events: edits, channel and server deliveries (in any order), push
 * timers, pushes that succeed or fail, pulls, tab reloads and closes. Then the world
 * settles: every message delivered, every timer fired, every push succeeds.
 *
 * Guarantees checked after settling:
 *   Agreement   every live tab, and the server when it's up, hold the same doc.
 *               Always, including with lost storage writes and the server down
 *               (then per browser).
 *   No loss     that doc includes every edit ever made, even by tabs that
 *               reloaded or closed before pushing. Holds whenever storage
 *               writes aren't lost.
 *
 * A lost write (IndexedDB unavailable or full) can lose an edit: if its tab
 * reloads before the edit reached any tab or the server, nothing has it.
 */

import { test } from 'node:test';
import assert from 'node:assert/strict';
import * as Doc from '../workspace/doc.ts';
import * as Sync from '../workspace/sync.ts';
import type { WorkspaceDoc } from '../workspace/doc.ts';
import type { Effect, SyncEvent, SyncState } from '../workspace/sync.ts';
import { bool, constant, int, oneOf, type Gen, type Source } from './lib/gen.ts';
import { forAll } from './lib/prop.ts';
import { applyOp, genOp } from './workspaceOps.ts';

// ---------------------------------------------------------------------------
// The simulated world
// ---------------------------------------------------------------------------

interface Tab {
  id: number;
  browser: number;
  state: SyncState;
  pushing: WorkspaceDoc | null;  // a push request in flight
}

interface Message { to: number; doc: unknown }

interface World {
  opts: Options;
  storage: WorkspaceDoc[];   // per browser
  skew: number[];            // per browser: how far its clock is off
  tabs: Tab[];               // live tabs
  channel: Message[];        // posted to other tabs, not delivered yet
  fromServer: Message[];     // relays and pull answers, not delivered yet
  storageLoads: number[];    // tabs whose storage load hasn't finished yet
  server: WorkspaceDoc | null;
  allEdits: WorkspaceDoc;    // join of every doc an edit produced
  editsIn: WorkspaceDoc[];   // the same, per browser
  now: number;
  nextTabId: number;
  log: string[];
}

interface Options {
  /** How the server relays: to every tab of other browsers, or (the shared-queue bug) one tab each. */
  relay: 'every-tab' | 'one-tab';
  pDropRelay: number;
  pPushFails: number;
  /** Server unreachable: every push fails, pulls get no answer. */
  serverDown?: boolean;
  /** Chance a storage write is lost (IndexedDB unavailable or full). */
  pLostSave?: number;
}

function deliver(world: World, tab: Tab, event: SyncEvent, src: Source): void {
  const { state, effects } = Sync.step(tab.state, event);
  tab.state = state;
  for (const effect of effects) perform(world, tab, effect, src);
}

function perform(world: World, tab: Tab, effect: Effect, src: Source): void {
  switch (effect.kind) {
    case 'save':  // an IndexedDB transaction: merges atomically, unless the write is lost
      if (!bool(world.opts.pLostSave ?? 0)(src)) {
        world.storage[tab.browser] = Doc.mergeDocs(world.storage[tab.browser], effect.doc);
      }
      break;
    case 'post':
      for (const other of world.tabs) {
        if (other.browser === tab.browser && other !== tab) world.channel.push({ to: other.id, doc: effect.doc });
      }
      break;
    case 'push':
      tab.pushing = effect.doc;
      break;
    case 'beacon':  // reaches the server unless it fails; nobody hears back
      if (!world.opts.serverDown && !bool(world.opts.pPushFails)(src)) serverReceives(world, tab, effect.doc, world.opts, src);
      break;
    case 'timer':
    case 'render':
      break;  // timers: Tab.state.timerPending says one is due
  }
}

/** A tab starts empty; its storage load and server pull arrive later. */
function openTab(world: World, browser: number, src: Source): Tab {
  const id = world.nextTabId++;
  const { state, effects } = Sync.init(`b${browser}t${id}`, null);
  const tab: Tab = { id, browser, state, pushing: null };
  world.tabs.push(tab);
  for (const effect of effects) perform(world, tab, effect, src);
  world.storageLoads.push(id);
  if (!world.opts.serverDown) world.fromServer.push({ to: id, doc: 'PULL' });  // answered with the server's doc on delivery
  return tab;
}

/** A tab's storage load finishes: it reads what is stored now. */
function finishStorageLoad(world: World, id: number, src: Source): void {
  const tab = tabById(world, id);
  if (tab) deliver(world, tab, { kind: 'fromStorage', doc: world.storage[tab.browser] }, src);
}

/** The server receives a push: merge it in, relay the result to other browsers. */
function serverReceives(world: World, from: Tab, doc: WorkspaceDoc, opts: Options, src: Source): void {
  world.server = world.server ? Doc.mergeDocs(world.server, doc) : doc;
  doc = world.server;
  const others = world.tabs.filter(t => t.browser !== from.browser);
  const browsers = [...new Set(others.map(t => t.browser))];
  for (const b of browsers) {
    const tabs = others.filter(t => t.browser === b);
    const targets = opts.relay === 'every-tab' ? tabs : [tabs[int(0, tabs.length - 1)(src)]];
    for (const t of targets) {
      if (bool(opts.pDropRelay)(src)) { world.log.push(`relay to tab ${t.id} dropped`); continue; }
      world.fromServer.push({ to: t.id, doc });
    }
  }
}

const tabById = (world: World, id: number) => world.tabs.find(t => t.id === id);

function receiveFromServer(world: World, msg: Message, src: Source): void {
  const tab = tabById(world, msg.to);
  if (!tab) return;  // tab reloaded since
  deliver(world, tab, { kind: 'fromServer', doc: msg.doc === 'PULL' ? world.server : msg.doc }, src);
}

function completePush(world: World, tab: Tab, ok: boolean, opts: Options, src: Source): void {
  const doc = tab.pushing!;
  tab.pushing = null;
  if (ok) serverReceives(world, tab, doc, opts, src);
  deliver(world, tab, { kind: 'pushed', ok }, src);
  if (ok) world.fromServer.push({ to: tab.id, doc: world.server });  // the PUT's answer: the merged doc
}

function newWorld(opts: Options, skew: number[]): World {
  return {
    opts,
    storage: [Doc.emptyDoc(), Doc.emptyDoc()],
    skew,
    tabs: [], channel: [], fromServer: [], storageLoads: [], server: null,
    allEdits: Doc.emptyDoc(), editsIn: [Doc.emptyDoc(), Doc.emptyDoc()], now: 1000, nextTabId: 0, log: [],
  };
}

/** A random history. */
function history(opts: Options): Gen<World> {
  return src => {
    const world = newWorld(opts, [0, 0].map(() => oneOf(constant(0), int(-5000, 5000))(src)));
    for (let b = 0; b < 2; b++) {
      const n = int(1, 3)(src);
      for (let i = 0; i < n; i++) openTab(world, b, src);
    }

    const steps = int(0, 40)(src);
    for (let i = 0; i < steps; i++) {
      world.now += int(0, 100)(src);
      const pick = <T>(xs: T[]) => xs[int(0, xs.length - 1)(src)];
      const timers = world.tabs.filter(t => t.state.timerPending);
      const pushes = world.tabs.filter(t => t.pushing);

      switch (int(0, 8)(src)) {
        case 0: {  // edit
          const tab = pick(world.tabs);
          const op = genOp(tab.state.doc)(src);
          deliver(world, tab, { kind: 'edit', edit: (d, s) => applyOp(d, op, s), now: world.now + world.skew[tab.browser] }, src);
          world.allEdits = Doc.mergeDocs(world.allEdits, tab.state.doc);
          world.editsIn[tab.browser] = Doc.mergeDocs(world.editsIn[tab.browser], tab.state.doc);
          world.log.push(`tab ${tab.id} edit ${op.t}`);
          break;
        }
        case 1: {  // a tab receives a channel message
          if (world.channel.length === 0) break;
          const msg = world.channel.splice(int(0, world.channel.length - 1)(src), 1)[0];
          const tab = tabById(world, msg.to);
          if (tab) deliver(world, tab, { kind: 'fromTab', doc: msg.doc }, src);
          world.log.push(`tab ${msg.to} gets channel message`);
          break;
        }
        case 2: {  // a tab receives from the server
          if (world.fromServer.length === 0) break;
          const msg = world.fromServer.splice(int(0, world.fromServer.length - 1)(src), 1)[0];
          receiveFromServer(world, msg, src);
          world.log.push(`tab ${msg.to} gets server message`);
          break;
        }
        case 3: {  // a push timer fires
          if (timers.length === 0) break;
          const tab = pick(timers);
          deliver(world, tab, { kind: 'timer' }, src);
          world.log.push(`tab ${tab.id} timer`);
          break;
        }
        case 4: {  // a push completes
          if (pushes.length === 0) break;
          const tab = pick(pushes);
          const ok = !opts.serverDown && !bool(opts.pPushFails)(src);
          completePush(world, tab, ok, opts, src);
          world.log.push(`tab ${tab.id} push ${ok ? 'ok' : 'failed'}`);
          break;
        }
        case 5: {  // a tab reloads: it flushes, then its memory, timers and messages are gone
          const tab = pick(world.tabs);
          deliver(world, tab, { kind: 'flush' }, src);
          world.tabs.splice(world.tabs.indexOf(tab), 1);
          const reopened = openTab(world, tab.browser, src);
          world.log.push(`tab ${tab.id} reloads as tab ${reopened.id}`);
          break;
        }
        case 8: {  // a tab's storage load finishes
          if (world.storageLoads.length === 0) break;
          const id = world.storageLoads.splice(int(0, world.storageLoads.length - 1)(src), 1)[0];
          finishStorageLoad(world, id, src);
          world.log.push(`tab ${id} loads storage`);
          break;
        }
        case 7: {  // a tab closes for good (keep at least one per browser)
          const tab = pick(world.tabs);
          if (world.tabs.filter(t => t.browser === tab.browser).length < 2) break;
          deliver(world, tab, { kind: 'flush' }, src);
          world.tabs.splice(world.tabs.indexOf(tab), 1);
          world.log.push(`tab ${tab.id} closes`);
          break;
        }
        case 6: {  // a tab pulls (page became visible)
          const tab = pick(world.tabs);
          if (!opts.serverDown) world.fromServer.push({ to: tab.id, doc: 'PULL' });
          world.log.push(`tab ${tab.id} pulls`);
          break;
        }
      }
    }
    return world;
  };
}

/**
 * Deliver everything, fire every timer, let every push succeed, until nothing
 * is left. With the server down, only the channel is drained.
 */
function settle(world: World): void {
  world.opts = { ...world.opts, pDropRelay: 0, pPushFails: 0, pLostSave: 0 };
  const noChoices: Source = { choose: () => 0 };  // relay 'one-tab' picks the first tab
  for (let rounds = 0; ; rounds++) {
    if (rounds > 10_000) throw new Error('sync did not settle (livelock)');
    const load = world.storageLoads.shift();
    if (load !== undefined) { finishStorageLoad(world, load, noChoices); continue; }
    const channelMsg = world.channel.shift();
    if (channelMsg) {
      const tab = tabById(world, channelMsg.to);
      if (tab) deliver(world, tab, { kind: 'fromTab', doc: channelMsg.doc }, noChoices);
      continue;
    }
    if (world.opts.serverDown) return;
    const serverMsg = world.fromServer.shift();
    if (serverMsg) { receiveFromServer(world, serverMsg, noChoices); continue; }
    const pushing = world.tabs.find(t => t.pushing);
    if (pushing) { completePush(world, pushing, true, world.opts, noChoices); continue; }
    const timer = world.tabs.find(t => t.state.timerPending);
    if (timer) { deliver(world, timer, { kind: 'timer' }, noChoices); continue; }
    return;
  }
}

/** Agreement: all live tabs hold the server's doc (or, server down, their browser's first tab's). */
function assertAgreement(world: World): void {
  for (const tab of world.tabs) {
    const reference = world.opts.serverDown
      ? world.tabs.find(t => t.browser === tab.browser)!.state.doc
      : world.server ?? Doc.emptyDoc();  // server empty: nobody had anything to push
    assert.ok(Doc.sameDoc(tab.state.doc, reference), `tab ${tab.id} disagrees`);
  }
}

/** No loss: every tab holds every edit made (server down: made in its own browser). */
function assertNoLoss(world: World): void {
  for (const tab of world.tabs) {
    const edits = world.opts.serverDown ? world.editsIn[tab.browser] : world.allEdits;
    assert.ok(Doc.sameDoc(Doc.mergeDocs(tab.state.doc, edits), tab.state.doc), `tab ${tab.id} is missing an edit`);
  }
}

const settled = (pullAtEnd: boolean) => (world: World) => {
  const history = world.log.slice();
  const lossy = (world.opts.pLostSave ?? 0) > 0;
  try {
    settle(world);
    if (pullAtEnd) {
      for (const t of world.tabs) world.fromServer.push({ to: t.id, doc: 'PULL' });
      settle(world);
    }
    assertAgreement(world);
    if (!lossy) assertNoLoss(world);
  } catch (e) {
    throw new Error(`${(e as Error).message}\nHistory:\n  ${history.join('\n  ')}`);
  }
};

// ---------------------------------------------------------------------------
// Properties
// ---------------------------------------------------------------------------

const runs = { runs: 300, maxShrinkMs: 20_000 };

test('agreement and no loss, with failing pushes and reloads', () => {
  forAll(history({ relay: 'every-tab', pDropRelay: 0, pPushFails: 0.2 }), settled(false), runs);
});

test('agreement and no loss when the server relays to only one tab per browser (shared queue), after a pull', () => {
  // The tab that takes an event off the shared queue may close before handling
  // it, which loses the event like a dropped relay: a pull is needed.
  forAll(history({ relay: 'one-tab', pDropRelay: 0, pPushFails: 0.2 }), settled(true), runs);
});

test('agreement and no loss with dropped relays, after each tab pulls once', () => {
  forAll(history({ relay: 'every-tab', pDropRelay: 0.3, pPushFails: 0.2 }), settled(true), runs);
});

test('agreement and no loss within each browser while the server is down', () => {
  forAll(history({ relay: 'every-tab', pDropRelay: 0, pPushFails: 0, serverDown: true }), settled(false), runs);
});

test('agreement when storage writes are lost (server up, and down)', () => {
  forAll(history({ relay: 'every-tab', pDropRelay: 0.3, pPushFails: 0.2, pLostSave: 0.3 }), settled(true), runs);
  forAll(history({ relay: 'every-tab', pDropRelay: 0, pPushFails: 0, serverDown: true, pLostSave: 0.3 }), settled(false), runs);
});

test('flush saves, beacons only if the server may be behind, and changes no state', () => {
  const idle = Sync.init('t', null).state;
  assert.deepEqual(Sync.step(idle, { kind: 'flush' }).effects.map(e => e.kind), ['save']);
  const edited = Sync.step(idle, { kind: 'edit', edit: anEdit, now: 1 }).state;
  const { state, effects } = Sync.step(edited, { kind: 'flush' });
  assert.deepEqual(effects.map(e => e.kind), ['save', 'beacon']);
  assert.deepEqual(state, edited, 'restored from the back/forward cache: carry on as before');
});

test('a tab closes after its pushes failed: a sibling tab pushes its edit', () => {
  // A rare history the random runs seldom hit, so it is spelled out here.
  const src: Source = { choose: () => 0 };
  const world = newWorld({ relay: 'every-tab', pDropRelay: 0, pPushFails: 1 }, [0, 0]);  // pushes fail for now
  const a = openTab(world, 0, src);
  const b = openTab(world, 0, src);
  openTab(world, 1, src);
  while (world.fromServer.length > 0) receiveFromServer(world, world.fromServer.shift()!, src);  // answer the opening pulls

  deliver(world, a, { kind: 'edit', edit: anEdit, now: 2000 }, src);
  world.allEdits = Doc.mergeDocs(world.allEdits, a.state.doc);
  const toB = world.channel.shift()!;
  deliver(world, b, { kind: 'fromTab', doc: toB.doc }, src);      // b has the edit
  deliver(world, a, { kind: 'timer' }, src);
  completePush(world, a, false, world.opts, src);                // a's push fails
  deliver(world, a, { kind: 'flush' }, src);                     // so does its beacon
  world.tabs.splice(world.tabs.indexOf(a), 1);                   // a is gone

  world.opts = { ...world.opts, pPushFails: 0 };                 // the network is back
  settle(world);
  assertAgreement(world);
  assertNoLoss(world);
});

// ---------------------------------------------------------------------------
// The state machine itself
// ---------------------------------------------------------------------------

const fresh = () => Sync.init('t', null).state;
const anEdit: Sync.Edit = (d, s) => Doc.create(d, 'workspaces', 'w2', { name: 'Two' }, s);

test('an edit saves, posts, renders and schedules exactly one push', () => {
  const { state, effects } = Sync.step(fresh(), { kind: 'edit', edit: anEdit, now: 1 });
  assert.deepEqual(effects.map(e => e.kind), ['save', 'post', 'render', 'timer']);
  const again = Sync.step(state, { kind: 'edit', edit: (d, s) => Doc.update(d, 'workspaces', 'w2', 'name', 'Deux', s), now: 2 });
  assert.deepEqual(again.effects.map(e => e.kind), ['save', 'post', 'render'], 'no second timer while one is pending');
});

test('a tab opened after an edit was posted still gets it, even when storage lost the edit', () => {
  // Tab A edits and posts to tab B; its storage write is lost. A reloads as C,
  // which starts empty and says hello. B answers before A's post reaches it.
  const posted = (s: Sync.Step) => s.effects.find(e => e.kind === 'post')!.doc;
  const fromA = posted(Sync.step(Sync.init('a', null).state, { kind: 'edit', edit: anEdit, now: 1000 }));
  const c = Sync.init('c', null);
  const b = Sync.step(Sync.init('b', null).state, { kind: 'fromTab', doc: posted(c) }).state;
  // A's post arrives at B: B must pass it on, since C wasn't open when A posted.
  const late = Sync.step(b, { kind: 'fromTab', doc: fromA });
  const cNow = Sync.step(c.state, { kind: 'fromTab', doc: posted(late) }).state;
  assert.ok(Doc.sameDoc(cNow.doc, late.state.doc));
});

test('an edit that changes nothing does nothing', () => {
  const { effects } = Sync.step(fresh(), { kind: 'edit', edit: d => d, now: 1 });
  assert.deepEqual(effects, []);
});

test('a failed push retries with doubling backoff, capped', () => {
  let s = Sync.step(fresh(), { kind: 'edit', edit: anEdit, now: 1 }).state;
  const delays: number[] = [];
  for (let i = 0; i < 8; i++) {
    s = Sync.step(s, { kind: 'timer' }).state;
    const r = Sync.step(s, { kind: 'pushed', ok: false });
    s = r.state;
    const timer = r.effects.find(e => e.kind === 'timer');
    assert.ok(timer && timer.kind === 'timer');
    delays.push(timer.ms);
  }
  assert.deepEqual(delays, [1000, 2000, 4000, 8000, 16000, 30000, 30000, 30000]);
  assert.ok(Sync.isOffline(s));
  s = Sync.step(s, { kind: 'timer' }).state;
  s = Sync.step(s, { kind: 'pushed', ok: true }).state;
  assert.ok(!Sync.isOffline(s));
});

test('an empty server is filled from what this browser has stored', () => {
  const stored = anEdit(Doc.emptyDoc(), { wall: 5, counter: 0, replica: 'earlier-tab' });
  const { state, effects } = Sync.step(Sync.init('t', stored).state, { kind: 'fromServer', doc: null });
  assert.ok(state.needsPush);
  assert.deepEqual(effects.map(e => e.kind), ['timer']);
});

test('a fresh tab and an empty server have nothing to say to each other', () => {
  assert.deepEqual(Sync.step(fresh(), { kind: 'fromServer', doc: null }).effects, []);
});

test('suspended: everything is ignored', () => {
  const s = Sync.step(fresh(), { kind: 'suspend' }).state;
  assert.deepEqual(Sync.step(s, { kind: 'edit', edit: anEdit, now: 1 }).effects, []);
  assert.deepEqual(Sync.step(s, { kind: 'fromServer', doc: null }).effects, []);
});

test('garbage from another tab is ignored', () => {
  for (const doc of [null, 42, 'x', { version: 3 }, { version: 2, windows: [] }]) {
    assert.deepEqual(Sync.step(fresh(), { kind: 'fromTab', doc }).effects, []);
  }
});
