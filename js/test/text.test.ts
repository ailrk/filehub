/*
 * Tests for workspace/text.ts, the Fugue text CRDT.
 *
 *   1. Edits do what they say on one replica (set, insert, remove).
 *   2. Replicas converge: same text whatever the delivery order, also with
 *      skewed clocks on a lossy network.
 *   3. Intent: concurrent edits all survive, and two people typing at the same
 *      spot don't interleave (Fugue's guarantee), forwards or backwards.
 *   4. Storage: a typed paragraph is one run; carets follow remote edits.
 */

import { test } from 'node:test';
import assert from 'node:assert/strict';
import * as Doc from '../workspace/doc.ts';
import * as Text from '../workspace/text.ts';
import type { Clock, Stamp, TextOwner, WorkspaceDoc } from '../workspace/doc.ts';
import { array, chain, elements, frequency, int, map, record, tuple, type Gen } from './lib/gen.ts';
import { forAll } from './lib/prop.ts';
import { deliveries } from './lib/exhaust.ts';
import { converged, simulation, type Model } from './lib/sim.ts';

const owner: TextOwner = { windowId: 'W', key: 'text' };

interface Replica { doc: WorkspaceDoc; clock: Clock; skew: number }

const newReplica = (name: string, skew = 0): Replica => ({ doc: Doc.emptyDoc(), clock: Doc.newClock(name), skew });

const at = (r: Replica, now: number, f: (doc: WorkspaceDoc, s: Stamp) => WorkspaceDoc): Replica => {
  const { clock, stamp } = Doc.tick(r.clock, now + r.skew);
  return { ...r, clock, doc: f(r.doc, stamp) };
};

const receive = (r: Replica, doc: WorkspaceDoc): Replica =>
  ({ ...r, doc: Doc.mergeDocs(r.doc, doc), clock: Doc.observe(r.clock, doc) });

const show = (r: Replica | WorkspaceDoc) => Text.text('doc' in r ? r.doc : r, owner);

/** Type `str` one keystroke at a time, starting at `index`. */
function type(r: Replica, index: number, str: string, now: number): Replica {
  for (const [i, ch] of [...str].entries()) r = at(r, now + i, (d, s) => Text.insert(d, owner, index + i, ch, s));
  return r;
}

/** Type `str` backwards: every keystroke goes in front of the previous one. */
function typeBackwards(r: Replica, index: number, str: string, now: number): Replica {
  for (const [i, ch] of [...str].reverse().entries()) r = at(r, now + i, (d, s) => Text.insert(d, owner, index, ch, s));
  return r;
}

// ---------------------------------------------------------------------------
// Generators
// ---------------------------------------------------------------------------

type Op =
  | { kind: 'insert'; at: number; str: string }
  | { kind: 'remove'; from: number; len: number }
  | { kind: 'set'; value: string };

const chunk: Gen<string> = map(array(elements('a', 'b', 'c', '\n'), { min: 1, max: 4 }), cs => cs.join(''));

/** An edit somewhere in a text of length `len`. */
const genOp = (len: number): Gen<Op> => frequency<Op>(
  [5, map(tuple(int(0, len), chunk), ([at, str]) => ({ kind: 'insert', at, str }))],
  [3, map(tuple(int(0, len), int(1, 3)), ([from, len]) => ({ kind: 'remove', from, len }))],
  [1, map(chunk, value => ({ kind: 'set', value }))],
);

function apply(doc: WorkspaceDoc, op: Op, stamp: Stamp): WorkspaceDoc {
  switch (op.kind) {
    case 'insert': return Text.insert(doc, owner, op.at, op.str, stamp);
    case 'remove': return Text.remove(doc, owner, op.from, op.from + op.len, stamp);
    case 'set':    return Text.setText(doc, owner, op.value, stamp);
  }
}

/** What an edit should do to the shown text. */
function expected(text: string, op: Op): string {
  switch (op.kind) {
    case 'insert': return text.slice(0, op.at) + op.str + text.slice(op.at);
    case 'remove': return text.slice(0, op.from) + text.slice(op.from + op.len);
    case 'set':    return op.value;
  }
}

/** A replica after a random run of edits. */
const edited = (from: Replica, start: number, maxSteps = 8): Gen<Replica> => src => {
  let r = from;
  const steps = int(0, maxSteps)(src);
  for (let i = 0; i < steps; i++) {
    const op = genOp(show(r).length)(src);
    r = at(r, start + i, (d, s) => apply(d, op, s));
  }
  return r;
};

/** Two replicas that share a history, then edit concurrently. */
const forked: Gen<[Replica, Replica]> = chain(edited(newReplica('base'), 1000), base =>
  tuple(edited(receive(newReplica('a'), base.doc), 2000), edited(receive(newReplica('b'), base.doc), 2000)));

// ---------------------------------------------------------------------------
// 1. Edits on one replica
// ---------------------------------------------------------------------------

test('every edit changes the shown text exactly as asked', () => {
  forAll(chain(edited(newReplica('r'), 0), r => tuple(constantGen(r), genOp(show(r).length))), ([r, op]) => {
    const after = at(r, 500, (d, s) => apply(d, op, s));
    assert.equal(show(after), expected(show(r), op));
  }, { runs: 500 });
});

test('setText makes the text exactly the value, whatever was there', () => {
  forAll(tuple(edited(newReplica('r'), 0), chunk), ([r, value]) => {
    assert.equal(show(at(r, 500, (d, s) => Text.setText(d, owner, value, s))), value);
  });
});

test('texts of different windows and keys are separate', () => {
  let r = newReplica('r');
  r = at(r, 1, (d, s) => Text.setText(d, owner, 'one', s));
  r = at(r, 2, (d, s) => Text.setText(d, { windowId: 'W', key: 'other' }, 'two', s));
  r = at(r, 3, (d, s) => Text.setText(d, { windowId: 'V', key: 'text' }, 'three', s));
  assert.equal(show(r), 'one');
  assert.equal(Text.text(r.doc, { windowId: 'W', key: 'other' }), 'two');
});

// ---------------------------------------------------------------------------
// 2. Convergence
// ---------------------------------------------------------------------------

test('two concurrent histories merge to the same text both ways', () => {
  forAll(forked, ([a, b]) => {
    assert.equal(show(Doc.mergeDocs(a.doc, b.doc)), show(Doc.mergeDocs(b.doc, a.doc)));
  }, { runs: 500 });
});

test('long concurrent histories (hundreds of runs) merge to the same text both ways', () => {
  const long = chain(edited(newReplica('base'), 1000, 300), base =>
    tuple(edited(receive(newReplica('a'), base.doc), 5000, 150), edited(receive(newReplica('b'), base.doc), 5000, 150)));
  forAll(long, ([a, b]) => {
    assert.equal(show(Doc.mergeDocs(a.doc, b.doc)), show(Doc.mergeDocs(b.doc, a.doc)));
  }, { runs: 20 });
});

test('three concurrent histories: every delivery order gives the same text', () => {
  forAll(chain(edited(newReplica('base'), 1000), base => tuple(
    edited(receive(newReplica('a'), base.doc), 2000),
    edited(receive(newReplica('b'), base.doc), 2000),
    edited(receive(newReplica('c'), base.doc), 2000),
  )), replicas => {
    const docs = replicas.map(r => r.doc);
    const texts = new Set<string>();
    for (const order of deliveries(docs, 1)) texts.add(show(order.reduce(Doc.mergeDocs, Doc.emptyDoc())));
    assert.equal(texts.size, 1);
  }, { runs: 100 });
});

const textModel: Model<Replica, Op> = {
  init: i => map(int(-50, 50), skew => newReplica(`r${i}`, skew)),
  genOp: r => genOp(show(r).length),
  apply: (r, op, now) => at(r, now, (d, s) => apply(d, op, s)),
  receive: (r, incoming) => receive(r, incoming.doc),
  observe: r => show(r),
};

test('replicas with skewed clocks on a lossy network converge to one text', () => {
  forAll(simulation(textModel, { replicas: 3, maxSteps: 60 }), converged(textModel), { runs: 1000 });
});

// ---------------------------------------------------------------------------
// 3. Intent
// ---------------------------------------------------------------------------

test('concurrent inserts and deletes all survive', () => {
  const base = at(newReplica('base'), 1, (d, s) => Text.setText(d, owner, 'hello world', s));
  const a = at(receive(newReplica('a'), base.doc), 10, (d, s) => Text.insert(d, owner, 5, ',', s));
  const b = at(receive(newReplica('b'), base.doc), 10, (d, s) => Text.remove(d, owner, 6, 11, s));
  const c = at(receive(newReplica('c'), base.doc), 10, (d, s) => Text.insert(d, owner, 11, '!', s));
  assert.equal(show([a, b, c].map(r => r.doc).reduce(Doc.mergeDocs)), 'hello, !');
});

test('two people deleting the same text at once delete it once', () => {
  const base = at(newReplica('base'), 1, (d, s) => Text.setText(d, owner, 'abcdef', s));
  const a = at(receive(newReplica('a'), base.doc), 10, (d, s) => Text.remove(d, owner, 1, 4, s));
  const b = at(receive(newReplica('b'), base.doc), 10, (d, s) => Text.remove(d, owner, 2, 5, s));
  assert.equal(show(Doc.mergeDocs(a.doc, b.doc)), 'af');
});

test('two people typing at the same spot at once: no interleaving', () => {
  // On top of a random history, so the spot may sit among deleted characters and other runs.
  forAll(record({ start: edited(newReplica('base'), 1, 20), at: int(0, 40), x: map(chunk, s => 'X' + s), y: map(chunk, s => 'Y' + s),
                  xBack: elements(false, true), yBack: elements(false, true) }),
    ({ start, at: pos, x, y, xBack, yBack }) => {
      const base = show(start);
      const i = Math.min(pos, base.length);
      const typeAs = (r: Replica, str: string, back: boolean) => back ? typeBackwards(r, i, str, 100) : type(r, i, str, 100);
      const a = typeAs(receive(newReplica('a'), start.doc), x, xBack);
      const b = typeAs(receive(newReplica('b'), start.doc), y, yBack);
      const merged = show(Doc.mergeDocs(a.doc, b.doc));
      const around = base.slice(0, i) + '|' + base.slice(i);
      assert.ok(
        merged === base.slice(0, i) + x + y + base.slice(i) || merged === base.slice(0, i) + y + x + base.slice(i),
        `${JSON.stringify(x)} and ${JSON.stringify(y)} typed at ${JSON.stringify(around)} gave ${JSON.stringify(merged)}`);
    }, { runs: 500 });
});

// ---------------------------------------------------------------------------
// 4. Storage and carets
// ---------------------------------------------------------------------------

test('a paragraph typed in one tab is one run, however many keystrokes', () => {
  const r = type(newReplica('a'), 0, 'the quick brown fox', 1);
  assert.equal(show(r), 'the quick brown fox');
  assert.equal(Object.keys(r.doc.textRuns).length, 1);
});

test("typing where another tab's text follows starts a new run there", () => {
  const base = type(newReplica('a'), 0, 'ac', 1);
  const b = type(receive(newReplica('b'), base.doc), 1, 'b', 10);
  const a = type(receive(base, b.doc), 1, 'X', 20);
  assert.equal(show(a), 'aXbc');
});

test('a caret stays after the same character when others edit before it', () => {
  const base = at(newReplica('base'), 1, (d, s) => Text.setText(d, owner, 'hello world', s));
  const before = Text.layout(base.doc, owner);
  const other = at(receive(newReplica('o'), base.doc), 10, (d, s) => Text.insert(d, owner, 0, '>> ', s));
  const after = Text.layout(other.doc, owner);
  assert.equal(Text.moveIndex(before, after, 5), 8, 'after "hello"');
  assert.equal(Text.moveIndex(before, after, 0), 0, 'at the start');
  const cut = at(other, 20, (d, s) => Text.remove(d, owner, 3, 9, s));
  assert.equal(Text.moveIndex(after, Text.layout(cut.doc, owner), 8), 3, 'its character was deleted: where it was');
});

function constantGen<T>(value: T): Gen<T> {
  return () => value;
}
