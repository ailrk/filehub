/*
 * Tests for workspace/doc.ts, the workspace CRDT.
 *
 *   1. Laws: mergeDocs is a join (commutative, associative, idempotent) on any
 *      docs, including hand-made ones with clashing stamps. This is what makes
 *      replicas converge.
 *   2. Intent: the right thing wins. An edit made after seeing a doc survives
 *      merging with it; edits only move a doc forward; the clock moves forward.
 *   3. Exhaustive: three concurrent edits, every possible delivery order (with
 *      duplicates), checked against a separate oracle for "latest action wins".
 *   4. Simulation: replicas with skewed clocks on a lossy network converge.
 *   5. Regressions: one test per bug found in the v1 design.
 */

import { test } from 'node:test';
import assert from 'node:assert/strict';
import { readFileSync } from 'node:fs';
import * as Doc from '../workspace/doc.ts';
import type { Stamp, WorkspaceDoc, Clock, Tables, TableName } from '../workspace/doc.ts';
import { array, bool, chain, constant, elements, int, map, oneOf, record, tuple, unfold, type Gen } from './lib/gen.ts';
import { forAll } from './lib/prop.ts';
import { inflationary, semilattice } from './lib/laws.ts';
import { deliveries, product } from './lib/exhaust.ts';
import { converged, simulation, type Model } from './lib/sim.ts';
import { applyOp, genOp, geometry, type Op } from './workspaceOps.ts';
import { jsonValue, richDoc } from './jsonGen.ts';

// ---------------------------------------------------------------------------
// Generators
// ---------------------------------------------------------------------------

/** Docs built from raw registers: tiny id and stamp pools so keys and stamps collide often. */
const rawDoc: Gen<WorkspaceDoc> = (() => {
  const stamp = record<Stamp>({ wall: int(0, 3), counter: int(0, 2), replica: elements('a', 'b') });
  const register = <T>(value: Gen<T>) => record({ value, stamp });
  const fieldsOf: Record<TableName, string[]> = {
    workspaces: ['name'],
    windows: ['meta', 'geometry', 'minimized'],
    hLinks: ['target', 'position', 'label', 'box'],
    cables: ['ends'],
    windowState: ['owner', 'value'],
    toolIcons: ['owner', 'position', 'box'],
    boxes: ['home', 'name', 'position'],
    textRuns: ['owner', 'origin', 'text'],
    textDeletes: ['owner', 'ranges'],
  };
  const entry = (fields: string[]) => (src: Parameters<Gen<unknown>>[0]) => {
    const out: Record<string, unknown> = { alive: register(bool())(src) };
    for (const f of fields) if (bool(0.7)(src)) out[f] = register(int(0, 2))(src);
    return out;
  };
  const table = (name: TableName) => map(array(tuple(elements('x', 'y', 'z'), entry(fieldsOf[name])), { max: 4 }),
    pairs => Object.fromEntries(pairs));
  const tables = (names: readonly TableName[]): Gen<Record<string, unknown>[]> => (src) => names.map(n => table(n)(src));
  return map(tables(Doc.TABLE_NAMES),
    ts => ({ version: 2, ...Object.fromEntries(Doc.TABLE_NAMES.map((n, i) => [n, ts[i]])) }) as WorkspaceDoc);
})();

// A replica: its doc, its clock, and how far its wall clock is off.
interface Replica { doc: WorkspaceDoc; clock: Clock; skew: number }

/** A local edit: take a stamp from the clock (at the replica's skewed time), apply. */
function edit(r: Replica, op: Op, now: number): Replica {
  const { clock, stamp } = Doc.tick(r.clock, now + r.skew);
  return { ...r, clock, doc: applyOp(r.doc, op, stamp) };
}

/** Receive another replica's doc. */
function receive(r: Replica, doc: WorkspaceDoc): Replica {
  return { ...r, doc: Doc.mergeDocs(r.doc, doc), clock: Doc.observe(r.clock, doc) };
}

const newReplica = (name: string, skew = 0): Replica =>
  ({ doc: Doc.emptyDoc(), clock: Doc.newClock(name), skew });

/** A replica after a random run of local edits, at times from `start`. */
function editsOn(r: Replica, start: number): Gen<Replica> {
  return map(unfold({ r, now: start }, ({ r, now }) =>
    map(tuple(genOp(r.doc), int(0, 20)), ([op, dt]) => ({ r: edit(r, op, now + dt), now: now + dt })), { max: 8 }),
    ({ r }) => r);
}

/** Two replicas that share a history, then edit concurrently. */
const forked: Gen<[Replica, Replica]> = chain(editsOn(newReplica('base'), 1000), base =>
  tuple(
    editsOn(receive(newReplica('a'), base.doc), 2000),
    editsOn(receive(newReplica('b'), base.doc), 2000),
  ));

// ---------------------------------------------------------------------------
// 1. Laws
// ---------------------------------------------------------------------------

test('mergeDocs is a join on arbitrary docs', () => {
  semilattice(rawDoc, Doc.mergeDocs, { runs: 500 });
});

test('mergeDocs is a join on realistic docs', () => {
  semilattice(map(forked, ([a]) => a.doc), Doc.mergeDocs);
});

test('mergeDocs is a join on docs with rich values and malformed registers', () => {
  semilattice(map(richDoc, d => d as WorkspaceDoc), Doc.mergeDocs, { runs: 500 });
});

test('compareJson is a total order that only ties on equal JSON', () => {
  const sign = (n: number) => Math.sign(n);
  forAll(tuple(jsonValue(), jsonValue()), ([a, b]) => {
    assert.equal(sign(Doc.compareJson(a, b)) + sign(Doc.compareJson(b, a)), 0, 'antisymmetric');
    assert.equal(Doc.compareJson(a, b) === 0, Doc.canonicalJson(a) === Doc.canonicalJson(b), 'ties only on equal JSON');
  }, { runs: 1000 });
  forAll(tuple(jsonValue(), jsonValue(), jsonValue()), ([a, b, c]) => {
    if (Doc.compareJson(a, b) <= 0 && Doc.compareJson(b, c) <= 0) assert.ok(Doc.compareJson(a, c) <= 0, 'transitive');
  }, { runs: 1000 });
  // JavaScript's order (UTF-16 code units), not code point order.
  assert.ok(Doc.compareJson('\u{1F600}', '\uFFFF') < 0);
});

test('the merge fixtures shared with the server still match this merge', () => {
  // If this fails after changing the merge: just gen_merge_fixtures, then make
  // the Haskell merge (NoodleOS/WorkspaceDoc.hs) pass test_unit again.
  const cases = JSON.parse(readFileSync(new URL('./fixtures/workspace-merge.json', import.meta.url), 'utf8')) as
    { a: WorkspaceDoc; b: WorkspaceDoc; merged: unknown }[];
  assert.ok(cases.length >= 50);
  for (const { a, b, merged } of cases) {
    assert.deepEqual(JSON.parse(JSON.stringify(Doc.mergeDocs(a, b))), merged);
  }
});

test('mergeDocs agrees with sameDoc', () => {
  forAll(tuple(rawDoc, rawDoc), ([a, b]) =>
    Doc.sameDoc(Doc.mergeDocs(a, b), Doc.mergeDocs(b, a)));
});

// ---------------------------------------------------------------------------
// 2. Intent
// ---------------------------------------------------------------------------

test('every edit only moves the doc forward (inflation)', () => {
  const stateAndOp = chain(editsOn(newReplica('r'), 1000), r => tuple(constant(r), genOp(r.doc)));
  inflationary(map(stateAndOp, ([r, op]) => [r.doc, { r, op }] as [WorkspaceDoc, { r: Replica; op: Op }]),
    (_doc, { r, op }) => edit(r, op, 5000).doc, Doc.mergeDocs);
});

test('edits never lower a register, even when given an old stamp', () => {
  // Normally edits carry the newest stamp. This guards callers that don't
  // (migration, replays, bugs): a stale write must lose, not overwrite.
  const stamp = record<Stamp>({ wall: int(0, 3), counter: int(0, 2), replica: elements('a', 'b') });
  const write = oneOf<(d: WorkspaceDoc, s: Stamp) => WorkspaceDoc>(
    map(elements('x', 'y', 'z'), id => (d, s) => Doc.update(d, 'windows', id, 'minimized', true, s)),
    map(elements('x', 'y', 'z'), id => (d, s) => Doc.remove(d, 'hLinks', id, s)),
    map(elements('x', 'y', 'z'), id => (d, s) => Doc.create(d, 'workspaces', id, { name: 'n' }, s)),
  );
  inflationary(tuple(rawDoc, tuple(write, stamp)), (doc, [w, s]) => w(doc, s), Doc.mergeDocs, { runs: 500 });
});

test('the clock issues stamps above everything it has observed', () => {
  forAll(tuple(rawDoc, int(0, 5)), ([doc, now]) => {
    const { stamp } = Doc.tick(Doc.observe(Doc.newClock('me'), doc), now);
    for (const name of Doc.TABLE_NAMES) {
      for (const entry of Object.values(doc[name])) {
        for (const r of Object.values(entry) as { stamp: Stamp }[]) {
          assert.ok(Doc.compareStamps(stamp, r.stamp) > 0, `issued ${JSON.stringify(stamp)} <= seen ${JSON.stringify(r.stamp)}`);
        }
      }
    }
  });
});

test('an edit made after seeing a doc survives merging with it', () => {
  forAll(chain(forked, ([a, b]) => tuple(constant(a), constant(b), genOp(receive(a, b.doc).doc))), ([a, b, op]) => {
    const after = edit(receive(a, b.doc), op, 0);  // time 0: wall clock far behind, causality must still win
    const merged = Doc.mergeDocs(b.doc, after.doc);
    assert.ok(Doc.sameDoc(merged, after.doc), 'merging with the older doc undid part of the edit');
  });
});

test('merge and edits never mutate their inputs', () => {
  const deepFreeze = <T>(x: T): T => {
    if (x && typeof x === 'object') { Object.values(x).forEach(deepFreeze); Object.freeze(x); }
    return x;
  };
  forAll(chain(forked, ([a, b]) => tuple(constant(a), constant(b), genOp(a.doc))), ([a, b, op]) => {
    deepFreeze(a); deepFreeze(b);
    Doc.mergeDocs(a.doc, b.doc);
    edit(a, op, 9999);
  });
});

// ---------------------------------------------------------------------------
// 3. Exhaustive: three concurrent edits on one window, every delivery order
// ---------------------------------------------------------------------------

test('every delivery order gives the latest-action-wins result', () => {
  // Shared start: one window W, seen by three replicas.
  const base = Doc.create(Doc.emptyDoc(), 'windows', 'W', {
    meta: { pluginName: 'p', title: 't', workspaceId: Doc.DEFAULT_WORKSPACE_ID },
    geometry: geometry(0), minimized: false,
  }, { wall: 1, counter: 0, replica: 'base' });

  // What each edit writes, as plain (field -> value) pairs: the oracle's view.
  type Write = { field: string; value: unknown };
  const alphabet: { name: string; writes: Write[]; apply: (d: WorkspaceDoc, s: Stamp) => WorkspaceDoc }[] = [
    { name: 'move', writes: [{ field: 'alive', value: true }, { field: 'geometry', value: geometry(5) }],
      apply: (d, s) => Doc.update(d, 'windows', 'W', 'geometry', geometry(5), s) },
    { name: 'minimize', writes: [{ field: 'alive', value: true }, { field: 'minimized', value: true }],
      apply: (d, s) => Doc.update(d, 'windows', 'W', 'minimized', true, s) },
    { name: 'retitle', writes: [{ field: 'alive', value: true }, { field: 'meta', value: { pluginName: 'p', title: 'B', workspaceId: Doc.DEFAULT_WORKSPACE_ID } }],
      apply: (d, s) => Doc.update(d, 'windows', 'W', 'meta', { pluginName: 'p', title: 'B', workspaceId: Doc.DEFAULT_WORKSPACE_ID }, s) },
    { name: 'close', writes: [{ field: 'alive', value: false }],
      apply: (d, s) => Doc.remove(d, 'windows', 'W', s) },
  ];
  // r0 and r1 edit at the same wall time (a tie broken by replica id); r2 later.
  const stamps: Stamp[] = [
    { wall: 10, counter: 0, replica: 'r0' },
    { wall: 10, counter: 0, replica: 'r1' },
    { wall: 20, counter: 0, replica: 'r2' },
  ];

  let checked = 0;
  for (const edits of product([alphabet, alphabet, alphabet])) {
    const snapshots = edits.map((e, i) => e.apply(base, stamps[i]));

    // Oracle: for each field, the value written with the largest stamp.
    const expected = new Map<string, unknown>();
    const best = new Map<string, Stamp>();
    edits.forEach((e, i) => e.writes.forEach(({ field, value }) => {
      const prev = best.get(field);
      if (!prev || Doc.compareStamps(stamps[i], prev) > 0) { best.set(field, stamps[i]); expected.set(field, value); }
    }));

    let first: WorkspaceDoc | null = null;
    for (const order of deliveries(snapshots, 2)) {
      const result = order.reduce(Doc.mergeDocs, base);
      if (first === null) first = result;
      else assert.ok(Doc.sameDoc(result, first), `order changed the result for ${edits.map(e => e.name)}`);
      checked++;
    }

    const w = first!.windows.W as unknown as Record<string, { value: unknown }>;
    for (const [field, value] of expected) {
      assert.deepEqual(w[field].value, value, `${edits.map(e => e.name)}: field ${field}`);
    }
  }
  // 4^3 = 64 edit combinations, times 222 ways to deliver 3 snapshots with up to 2 copies each.
  assert.equal(checked, 64 * 222);
});

// ---------------------------------------------------------------------------
// 4. Simulation
// ---------------------------------------------------------------------------

const replicaModel: Model<Replica, Op> = {
  // Some replicas run with a wall clock up to 5 s off.
  init: i => map(oneOf(constant(0), int(-5000, 5000)), skew => newReplica(`r${i}`, skew)),
  genOp: r => genOp(r.doc),
  apply: edit,
  receive: (r, incoming) => receive(r, incoming.doc),
  observe: r => r.doc,
};

test('replicas with skewed clocks on a lossy network converge', () => {
  forAll(simulation(replicaModel, { replicas: 3, maxSteps: 40 }), converged(replicaModel), { runs: 300 });
});

// ---------------------------------------------------------------------------
// 5. Regressions (bugs in the v1 design)
// ---------------------------------------------------------------------------

/** Helpers for hand-written scenarios: a replica named `name` acting at time `now`. */
const at = (r: Replica, now: number, f: (doc: WorkspaceDoc, s: Stamp) => WorkspaceDoc): Replica => {
  const { clock, stamp } = Doc.tick(r.clock, now + r.skew);
  return { ...r, clock, doc: f(r.doc, stamp) };
};
const windowFields = (x = 0): Tables['windows'] => ({
  meta: { pluginName: 'p', title: 't', workspaceId: Doc.DEFAULT_WORKSPACE_ID },
  geometry: geometry(x), minimized: false,
});
const linkFields: Tables['hLinks'] = {
  target: { workspaceId: Doc.DEFAULT_WORKSPACE_ID, targetId: 't', path: '/f', clientPath: 'f', mime: '', icon: '', mtime: '', atime: '', size: '' },
  position: { x: 0, y: 0 }, label: null,
};

test('bug 1: a deleted home link does not come back when a stale tab saves', () => {
  let a = at(newReplica('a'), 100, (d, st) => Doc.create(d, 'hLinks', 'H', linkFields, st));
  let b = receive(newReplica('b'), a.doc);
  a = at(a, 200, (d, st) => Doc.remove(d, 'hLinks', 'H', st));                    // A deletes H
  b = at(b, 150, (d, st) => Doc.create(d, 'windows', 'W', windowFields(), st));    // B saves; its doc still has H
  a = receive(a, b.doc);
  b = receive(b, a.doc);
  assert.equal(Doc.get(a.doc, 'hLinks', 'H'), null);
  assert.equal(Doc.get(b.doc, 'hLinks', 'H'), null);
});

test('bug 2: a window opened locally survives an older state from the server', () => {
  const server = at(newReplica('server-device'), 100, (d, st) => Doc.create(d, 'windows', 'old', windowFields(), st));
  let local = receive(newReplica('local'), server.doc);
  local = at(local, 200, (d, st) => Doc.create(d, 'windows', 'new', windowFields(), st));
  local = receive(local, server.doc);  // e.g. page load fetches the older server copy
  assert.ok(Doc.get(local.doc, 'windows', 'new'));
  assert.ok(Doc.get(local.doc, 'windows', 'old'));
});

test('bug 3: two fresh devices share one default workspace', () => {
  const a = newReplica('a');
  const b = newReplica('b');
  const merged = Doc.mergeDocs(a.doc, b.doc);
  assert.deepEqual(Doc.live(merged, 'workspaces').map(w => w.id), [Doc.DEFAULT_WORKSPACE_ID]);

  // A rename on one device beats the other device's fresh default.
  const renamed = at(a, 100, (d, st) => Doc.update(d, 'workspaces', Doc.DEFAULT_WORKSPACE_ID, 'name', 'Main', st));
  assert.equal(Doc.get(Doc.mergeDocs(newReplica('c').doc, renamed.doc), 'workspaces', Doc.DEFAULT_WORKSPACE_ID)?.name, 'Main');
});

test('bug 3: v1 provisional workspaces from two devices migrate into the one default', () => {
  const v1 = (wsId: string, winId: string): Doc.DocV1 => ({
    version: 1,
    workspaces: [{ id: wsId, name: 'Workspace 1', updatedAt: 0, hLinks: [] }],
    windows: [{ id: winId, pluginName: 'p', title: 't', workspaceId: wsId, minimized: false, x: 0, y: 0, width: 1, height: 1, updatedAt: 5 }],
    cables: [],
  });
  const merged = Doc.mergeDocs(Doc.fromV1(v1('ws-a', 'w1')), Doc.fromV1(v1('ws-b', 'w2')));
  assert.deepEqual(Doc.live(merged, 'workspaces').map(w => w.id), [Doc.DEFAULT_WORKSPACE_ID]);
  assert.deepEqual(Doc.live(merged, 'windows').map(w => w.meta.workspaceId), [Doc.DEFAULT_WORKSPACE_ID, Doc.DEFAULT_WORKSPACE_ID]);
});

test('bug 6: a move in one tab and a viewer navigation in another both survive', () => {
  const base = at(newReplica('base'), 100, (d, st) => Doc.create(d, 'windows', 'V', windowFields(), st));
  const a = at(receive(newReplica('a'), base.doc), 200, (d, st) => Doc.update(d, 'windows', 'V', 'geometry', geometry(42), st));
  const b = at(receive(newReplica('b'), base.doc), 201, (d, st) => Doc.setWindowState(d, 'V', Doc.VIEWER_LOCATION_KEY, { path: '/next.png' }, st));
  const merged = Doc.mergeDocs(a.doc, b.doc);
  assert.equal(Doc.get(merged, 'windows', 'V')!.geometry.x, 42);
  assert.deepEqual(Doc.getWindowState(merged, 'V', Doc.VIEWER_LOCATION_KEY), { path: '/next.png' });
});

test('bug 7: a device with a clock an hour fast cannot win forever', () => {
  const HOUR = 3_600_000;
  const fast = at(newReplica('fast', HOUR), 100, (d, st) => Doc.create(d, 'windows', 'W', windowFields(1), st));
  let slow = receive(newReplica('slow'), fast.doc);
  slow = at(slow, 200, (d, st) => Doc.update(d, 'windows', 'W', 'geometry', geometry(2), st));
  assert.equal(Doc.get(Doc.mergeDocs(fast.doc, slow.doc), 'windows', 'W')?.geometry.x, 2);
});

test('bug 8: windows in the default workspace survive a remote doc with other workspaces', () => {
  const remote = at(newReplica('remote'), 100, (d, st) => Doc.create(d, 'workspaces', 'other', { name: 'Other' }, st));
  const local = at(newReplica('local'), 50, (d, st) => Doc.create(d, 'windows', 'W', windowFields(), st));
  const merged = Doc.mergeDocs(local.doc, remote.doc);
  assert.ok(Doc.get(merged, 'windows', 'W'));
  assert.ok(Doc.get(merged, 'workspaces', Doc.DEFAULT_WORKSPACE_ID));
});

test('cables: the same connection made twice is one cable; hidden while its window is closed', () => {
  const ends = { fromWindowId: 'A', toWindowId: 'B', toPortName: 'in' };
  const id = Doc.cableId(ends);
  let r = newReplica('r');
  r = at(r, 1, (d, st) => Doc.create(d, 'windows', 'A', windowFields(), st));
  r = at(r, 2, (d, st) => Doc.create(d, 'windows', 'B', windowFields(), st));
  const x = at(r, 3, (d, st) => Doc.create(d, 'cables', id, { ends }, st));
  const y = at({ ...r, clock: Doc.newClock('other') }, 3, (d, st) => Doc.create(d, 'cables', id, { ends }, st));
  let doc = Doc.mergeDocs(x.doc, y.doc);
  assert.equal(Doc.live(doc, 'cables').length, 1);

  let rr = { ...x, doc };
  rr = at(rr, 4, (d, st) => Doc.remove(d, 'windows', 'B', st));
  assert.equal(Doc.visibleCables(rr.doc).length, 0, 'hidden while B is closed');
  rr = at(rr, 5, (d, st) => Doc.update(d, 'windows', 'B', 'minimized', false, st));
  assert.equal(Doc.visibleCables(rr.doc).length, 1, 'back when B is back');
});

test('plugin state: different keys set at once both survive; one key is last-writer-wins', () => {
  const base = at(newReplica('base'), 100, (d, st) => Doc.create(d, 'windows', 'W', windowFields(), st));
  const a = at(receive(newReplica('a'), base.doc), 200, (d, st) => Doc.setWindowState(d, 'W', 'pattern', 'err', st));
  const b = at(receive(newReplica('b'), base.doc), 201, (d, st) => Doc.setWindowState(d, 'W', 'interval', 5, st));
  const merged = Doc.mergeDocs(a.doc, b.doc);
  assert.equal(Doc.getWindowState(merged, 'W', 'pattern'), 'err');
  assert.equal(Doc.getWindowState(merged, 'W', 'interval'), 5);

  const later = at(receive(b, a.doc), 300, (d, st) => Doc.setWindowState(d, 'W', 'pattern', 'warn', st));
  assert.equal(Doc.getWindowState(Doc.mergeDocs(a.doc, later.doc), 'W', 'pattern'), 'warn');
  assert.equal(Doc.getWindowState(merged, 'W', 'missing'), undefined);
});

test('a v2 doc from before windowState still parses', () => {
  const { windowState: _, ...older } = Doc.emptyDoc();
  const parsed = Doc.parseDoc(JSON.parse(JSON.stringify(older)));
  assert.ok(parsed);
  assert.deepEqual(parsed.windowState, {});
  assert.equal(Doc.parseDoc({ ...older, windowState: [] }), null, 'a table that is not an object is rejected');
});

test("the viewer's location moves from the old pluginState field into windowState", () => {
  // v1: the window's pluginState.
  const v1: Doc.DocV1 = {
    version: 1, workspaces: [], cables: [],
    windows: [{ id: 'V', pluginName: Doc.VIEWER_PLUGIN, title: 'Viewer', workspaceId: 'x', minimized: false,
                x: 0, y: 0, width: 1, height: 1, updatedAt: 7, pluginState: { path: '/a.png' } }],
  };
  assert.deepEqual(Doc.getWindowState(Doc.fromV1(v1), 'V', Doc.VIEWER_LOCATION_KEY), { path: '/a.png' });

  // First v2 docs: a pluginState register on the window entry.
  const stamp = { wall: 5, counter: 0, replica: 'old' };
  const early = Doc.create(Doc.emptyDoc(), 'windows', 'V', windowFields(), stamp) as any;
  early.windows.V.meta = { value: { pluginName: Doc.VIEWER_PLUGIN, title: 'Viewer', workspaceId: 'default' }, stamp };
  early.windows.V.pluginState = { value: { path: '/b.png' }, stamp };
  const parsed = Doc.parseDoc(JSON.parse(JSON.stringify(early)))!;
  assert.deepEqual(Doc.getWindowState(parsed, 'V', Doc.VIEWER_LOCATION_KEY), { path: '/b.png' });
  assert.ok(!('pluginState' in parsed.windows.V), 'the old field is gone');

  // Two replicas converting the same old doc agree, and a newer location wins.
  const newer = Doc.setWindowState(parsed, 'V', Doc.VIEWER_LOCATION_KEY, { path: '/c.png' }, { wall: 9, counter: 0, replica: 'new' });
  const again = Doc.mergeDocs(newer, Doc.parseDoc(JSON.parse(JSON.stringify(early)))!);
  assert.deepEqual(Doc.getWindowState(again, 'V', Doc.VIEWER_LOCATION_KEY), { path: '/c.png' });
});

test('pruneTombstones drops only old tombstones', () => {
  let r = newReplica('r');
  r = at(r, 1000, (d, st) => Doc.create(d, 'windows', 'old', windowFields(), st));
  r = at(r, 1001, (d, st) => Doc.remove(d, 'windows', 'old', st));
  r = at(r, 9000, (d, st) => Doc.create(d, 'windows', 'recent', windowFields(), st));
  r = at(r, 9001, (d, st) => Doc.remove(d, 'windows', 'recent', st));
  r = at(r, 9002, (d, st) => Doc.create(d, 'windows', 'alive', windowFields(), st));
  const pruned = Doc.pruneTombstones(r.doc, 10_000, 5_000);
  assert.deepEqual(Object.keys(pruned.windows).sort(), ['alive', 'recent']);
});


test('removing a workspace removes everything on it, and nothing else', () => {
  const at = (wall: number, replica = 'a'): Stamp => ({ wall, counter: 0, replica });
  const win = (ws: string) => ({
    meta: { pluginName: 'P', title: 'T', workspaceId: ws },
    geometry: { x: 0, y: 0, width: 100, height: 100 }, minimized: false,
  });
  const link = (ws: string) => ({
    target: { workspaceId: ws, targetId: 't', path: '/f', clientPath: 'f', mime: 'text/plain', icon: 'file', mtime: '', atime: '', size: '1' },
    position: { x: 0, y: 0 }, label: null,
  });
  let doc = Doc.create(Doc.emptyDoc(), 'workspaces', 'W', { name: 'Doomed' }, at(1));
  doc = Doc.create(doc, 'windows', 'w1', win('W'), at(2));
  doc = Doc.create(doc, 'windows', 'w2', win('W'), at(2));
  doc = Doc.create(doc, 'windows', 'keep', win(Doc.DEFAULT_WORKSPACE_ID), at(2));
  const inside = { fromWindowId: 'w1', toWindowId: 'w2', toPortName: 'in' };
  const across = { fromWindowId: 'keep', toWindowId: 'w1', toPortName: 'in' };
  doc = Doc.create(doc, 'cables', Doc.cableId(inside), { ends: inside }, at(3));
  doc = Doc.create(doc, 'cables', Doc.cableId(across), { ends: across }, at(3));
  doc = Doc.setWindowState(doc, 'w1', 'k', 1, at(3));
  doc = Doc.setWindowState(doc, 'keep', 'k', 1, at(3));
  doc = Doc.create(doc, 'hLinks', 'h1', link('W'), at(3));
  doc = Doc.create(doc, 'hLinks', 'h2', link(Doc.DEFAULT_WORKSPACE_ID), at(3));
  doc = Doc.placeToolIcon(doc, 'W', 'tool', { x: 1, y: 1 }, at(3));
  doc = Doc.placeToolIcon(doc, Doc.DEFAULT_WORKSPACE_ID, 'tool', { x: 1, y: 1 }, at(3));
  doc = Doc.create(doc, 'boxes', 'b1', { home: { workspaceId: 'W' }, name: 'Box', position: { x: 0, y: 0 } }, at(3));
  doc = Doc.create(doc, 'boxes', 'b2', { home: { workspaceId: Doc.DEFAULT_WORKSPACE_ID }, name: 'Box', position: { x: 0, y: 0 } }, at(3));

  const removed = Doc.removeWorkspace(doc, 'W', at(10));
  const ids = (t: TableName) => Doc.live(removed, t).map(e => e.id).sort();
  assert.deepEqual(ids('workspaces'), [Doc.DEFAULT_WORKSPACE_ID]);
  assert.deepEqual(ids('windows'), ['keep']);
  assert.deepEqual(ids('cables'), [], 'cables inside it, and to it from other workspaces');
  assert.deepEqual(ids('windowState'), [Doc.windowStateId('keep', 'k')]);
  assert.deepEqual(ids('hLinks'), ['h2']);
  assert.deepEqual(ids('toolIcons'), [Doc.toolIconId(Doc.DEFAULT_WORKSPACE_ID, 'tool')]);
  assert.deepEqual(ids('boxes'), ['b2']);

  // Moving one of its windows elsewhere at the same time revives that window
  // (an edit wins over a delete), but it stays hidden: its workspace is gone.
  const moved = Doc.update(doc, 'windows', 'w1', 'geometry', { x: 5, y: 5, width: 100, height: 100 }, at(11, 'b'));
  const merged = Doc.mergeDocs(removed, moved);
  assert.deepEqual(Doc.visibleWindows(merged).map(w => w.id), ['keep']);
  assert.deepEqual(Doc.visibleCables(merged), []);
});

test('a tool icon goes in a box keeping its place; one never moved gets an entry where it stood', () => {
  const ws = Doc.DEFAULT_WORKSPACE_ID;
  const at = (wall: number, replica = 'a'): Stamp => ({ wall, counter: 0, replica });
  const icon = (doc: WorkspaceDoc, tool: string) => Doc.get(doc, 'toolIcons', Doc.toolIconId(ws, tool));

  // Moved before: boxing changes only `box`, and a move made at the same time elsewhere still lands.
  const placed = Doc.placeToolIcon(Doc.emptyDoc(), ws, 'moved', { x: 5, y: 5 }, at(1));
  const boxed = Doc.boxToolIcon(placed, ws, 'moved', { x: 99, y: 99 }, 'b', at(2));
  const movedElsewhere = Doc.placeToolIcon(placed, ws, 'moved', { x: 7, y: 7 }, at(3, 'b'));
  const both = icon(Doc.mergeDocs(boxed, movedElsewhere), 'moved');
  assert.deepEqual([both?.position, both?.box], [{ x: 7, y: 7 }, 'b']);

  // Never moved: there's no entry, so one is made, standing where the icon was shown.
  const fresh = icon(Doc.boxToolIcon(Doc.emptyDoc(), ws, 'fresh', { x: 3, y: 4 }, 'b', at(1)), 'fresh');
  assert.deepEqual([fresh?.position, fresh?.box], [{ x: 3, y: 4 }, 'b']);

  // Out again.
  assert.equal(icon(Doc.boxToolIcon(boxed, ws, 'moved', { x: 0, y: 0 }, null, at(4)), 'moved')?.box, null);
});
