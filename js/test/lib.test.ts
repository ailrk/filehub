/*
 * Tests for the test library itself: if these pass, a passing property test
 * means something.
 */

import { test } from 'node:test';
import assert from 'node:assert/strict';
import { array, bool, chain, int, makeSource, record, tuple, unfold } from './lib/gen.ts';
import { findCounterexample, forAll } from './lib/prop.ts';
import { commutative, semilattice } from './lib/laws.ts';
import { deliveries, interleavings, permutations } from './lib/exhaust.ts';
import { converged, simulation, type Model } from './lib/sim.ts';
import { splitmix32 } from './lib/random.ts';

test('same seed, same values', () => {
  const gen = array(int(0, 1000));
  const run = () => gen(makeSource([], splitmix32(42)));
  assert.deepEqual(run(), run());
});

test('generators respect their bounds', () => {
  forAll(tuple(int(-5, 5), array(int(0, 3), { min: 2, max: 4 })), ([n, xs]) => {
    assert.ok(n >= -5 && n <= 5);
    assert.ok(xs.length >= 2 && xs.length <= 4);
    assert.ok(xs.every(x => x >= 0 && x <= 3));
  });
});

test('a true property passes', () => {
  assert.equal(findCounterexample(array(int(0, 9)), xs => xs.length >= 0), null);
});

test('shrinks an integer to the boundary', () => {
  const cex = findCounterexample(int(0, 1000), n => n < 400, { seed: 1 });
  assert.equal(cex?.value, 400);
});

test('shrinks an array to the single offending element', () => {
  const cex = findCounterexample(array(int(0, 100)), xs => xs.every(x => x < 50), { seed: 7 });
  assert.deepEqual(cex?.value, [50]);
});

test('shrinks through chain and record', () => {
  const gen = chain(int(1, 5), n => record({ n: int(n, n), xs: array(int(0, 9), { min: n, max: n }) }));
  const cex = findCounterexample(gen, ({ xs }) => xs.reduce((a, b) => a + b, 0) < 10, { seed: 3 });
  assert.ok(cex);
  assert.equal(cex.value.xs.reduce((a, b) => a + b, 0), 10, 'shrunk to exactly the threshold');
});

test('unfold shrinks to the shortest failing history', () => {
  const counter = unfold(0, n => () => n + 1, { max: 50 });  // counts its steps
  const cex = findCounterexample(counter, n => n < 3, { seed: 5 });
  assert.equal(cex?.value, 3);
});

test('forAll reports seed and counterexample', () => {
  assert.throws(() => forAll(int(0, 10), n => n < 5, { seed: 9 }), /seed 9[\s\S]*Minimal counterexample:\s+5/);
});

test('law checks accept a join and reject a non-join', () => {
  semilattice(int(0, 100), Math.max);
  assert.throws(() => commutative(int(0, 100), (a, b) => a - b, { seed: 2 }), /commutativity/);
  assert.throws(() => semilattice(int(0, 100), (a, b) => a + b, { seed: 2 }), /does not hold/);
});

test('exhaust: counts and order preservation', () => {
  assert.equal([...permutations([1, 2, 3])].length, 6);

  const all = [...interleavings([[1, 2], [3, 4]])];
  assert.equal(all.length, 6);
  for (const seq of all) {
    assert.ok(seq.indexOf(1) < seq.indexOf(2) && seq.indexOf(3) < seq.indexOf(4));
  }

  // each of a, b once or twice: (1,1)=2, (1,2)=3, (2,1)=3, (2,2)=6 arrangements
  assert.equal([...deliveries(['a', 'b'], 2)].length, 14);
});

// A max-register converges; a "last message wins" register does not.
const maxModel: Model<number, number> = {
  init: () => () => 0,
  genOp: () => int(0, 100),
  apply: (s, x) => Math.max(s, x),
  receive: (s, incoming) => Math.max(s, incoming),
  observe: s => s,
};

test('sim: a join-based model converges', () => {
  forAll(simulation(maxModel), converged(maxModel));
});

test('sim: a model with a non-join merge is caught', () => {
  const broken: Model<number, number> = { ...maxModel, receive: (_s, incoming) => incoming };
  const cex = findCounterexample(simulation(broken), converged(broken), { seed: 11 });
  assert.ok(cex, 'expected the broken model to diverge');
  assert.ok(cex.value.events.length <= 6, `expected a short shrunk history, got ${cex.value.events.length} events`);
});

test('bool(0) and bool(1) are constant', () => {
  forAll(tuple(bool(0), bool(1)), ([f, t]) => !f && t);
});
