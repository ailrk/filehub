/*
 * Reusable algebraic law checks.
 *
 * A state-based CRDT converges if its merge is a join: commutative, associative
 * and idempotent. Then replicas that have received the same states, in any
 * order and any number of times, end up equal.
 */

import { isDeepStrictEqual } from 'node:util';
import { tuple, type Gen } from './gen.ts';
import { forAll, show, type PropOptions } from './prop.ts';

export interface LawOptions<T> extends PropOptions {
  /** Equality on T. Default: deep structural equality. */
  eq?: (a: T, b: T) => boolean;
}

function expectEqual<T>(law: string, lhs: T, rhs: T, eq: (a: T, b: T) => boolean): void {
  if (!eq(lhs, rhs)) {
    throw new Error(`${law} does not hold:\n  left:  ${show(lhs)}\n  right: ${show(rhs)}`);
  }
}

/** merge(a, b) = merge(b, a) */
export function commutative<T>(gen: Gen<T>, merge: (a: T, b: T) => T, opts: LawOptions<T> = {}): void {
  const eq = opts.eq ?? isDeepStrictEqual;
  forAll(tuple(gen, gen), ([a, b]) =>
    expectEqual('commutativity', merge(a, b), merge(b, a), eq), opts);
}

/** merge(merge(a, b), c) = merge(a, merge(b, c)) */
export function associative<T>(gen: Gen<T>, merge: (a: T, b: T) => T, opts: LawOptions<T> = {}): void {
  const eq = opts.eq ?? isDeepStrictEqual;
  forAll(tuple(gen, gen, gen), ([a, b, c]) =>
    expectEqual('associativity', merge(merge(a, b), c), merge(a, merge(b, c)), eq), opts);
}

/** merge(a, a) = a */
export function idempotent<T>(gen: Gen<T>, merge: (a: T, b: T) => T, opts: LawOptions<T> = {}): void {
  const eq = opts.eq ?? isDeepStrictEqual;
  forAll(gen, a => expectEqual('idempotence', merge(a, a), a, eq), opts);
}

/** All three: `merge` is a join, so replicas using it converge. */
export function semilattice<T>(gen: Gen<T>, merge: (a: T, b: T) => T, opts: LawOptions<T> = {}): void {
  commutative(gen, merge, opts);
  associative(gen, merge, opts);
  idempotent(gen, merge, opts);
}

/**
 * `op` only ever moves a state up: merge(s, op(s)) = op(s). Edits that pass
 * this can be shipped as whole states, since receiving the new state is the
 * same as applying the edit.
 */
export function inflationary<T, A>(
  gen: Gen<[T, A]>, op: (s: T, arg: A) => T, merge: (a: T, b: T) => T, opts: LawOptions<T> = {},
): void {
  const eq = opts.eq ?? isDeepStrictEqual;
  forAll(gen, ([s, arg]) => {
    const after = op(s, arg);
    expectEqual('inflation', merge(s, after), after, eq);
  }, opts);
}
