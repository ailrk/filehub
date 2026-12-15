/*
 * Property testing: run a property against many generated values; on failure,
 * shrink the value to a minimal counterexample and report how to reproduce it.
 *
 *   forAll(array(int(0, 100)), xs => xs.every(x => x < 50));
 *   // fails with the minimal counterexample [50]
 *
 * A property fails if it throws or returns false.
 *
 * Seeds: every run is derived from one master seed. A failure prints it;
 * rerun with PROP_SEED=<seed> to get the same runs, or pass { seed } in code.
 */

import { makeSource, type Gen } from './gen.ts';
import { deriveSeed, freshSeed, splitmix32 } from './random.ts';

export interface PropOptions {
  /** Number of generated cases. Default 200, or PROP_RUNS. */
  runs?: number;
  /** Master seed. Default PROP_SEED, else random. */
  seed?: number;
  /** Upper bound on shrink attempts. */
  maxShrinks?: number;
  /** Stop shrinking after this long and report the smallest case so far. Default 10 s. */
  maxShrinkMs?: number;
}

export interface Counterexample<T> {
  value: T;
  error: unknown;
  seed: number;
  run: number;
  shrinkSteps: number;
  /** Shrinking ran out of time; the counterexample may not be minimal. */
  shrinkTimedOut: boolean;
}

type Outcome = { failed: false } | { failed: true; error: unknown };

function check<T>(property: (value: T) => unknown, value: T): Outcome {
  try {
    return property(value) === false
      ? { failed: true, error: new Error('property returned false') }
      : { failed: false };
  } catch (error) {
    return { failed: true, error };
  }
}

function envNumber(name: string): number | undefined {
  const raw = typeof process !== 'undefined' ? process.env[name] : undefined;
  return raw === undefined || raw === '' ? undefined : Number(raw);
}

/** Run the property; return the shrunk counterexample, or null if every run passed. */
export function findCounterexample<T>(
  gen: Gen<T>,
  property: (value: T) => unknown,
  opts: PropOptions = {},
): Counterexample<T> | null {
  const seed = opts.seed ?? envNumber('PROP_SEED') ?? freshSeed();
  const runs = opts.runs ?? envNumber('PROP_RUNS') ?? 200;

  for (let run = 0; run < runs; run++) {
    const src = makeSource([], splitmix32(deriveSeed(seed, run)));
    const value = gen(src);
    const outcome = check(property, value);
    if (outcome.failed) {
      const budget = { attempts: opts.maxShrinks ?? 5000, deadline: Date.now() + (opts.maxShrinkMs ?? 10_000) };
      const shrunk = shrink(gen, property, src.used, value, outcome.error, budget);
      return { ...shrunk, seed, run };
    }
  }
  return null;
}

/** Like findCounterexample, but throws a readable report on failure. */
export function forAll<T>(gen: Gen<T>, property: (value: T) => unknown, opts: PropOptions = {}): void {
  const cex = findCounterexample(gen, property, opts);
  if (cex) throw new Error(report(cex));
}

// ---------------------------------------------------------------------------
// Shrinking
//
// We shrink the recorded choices, not the value. A candidate list of choices is
// kept if (1) replaying it still fails, and (2) the choices it actually used are
// simpler: shorter, or the same length and smaller in the first place they differ.
// Every accepted step is strictly simpler, so shrinking always terminates.
// ---------------------------------------------------------------------------

const DELETE_SIZES = [64, 48, 32, ...Array.from({ length: 24 }, (_, i) => 24 - i)];

function simpler(a: readonly number[], b: readonly number[]): boolean {
  if (a.length !== b.length) return a.length < b.length;
  for (let i = 0; i < a.length; i++) if (a[i] !== b[i]) return a[i] < b[i];
  return false;
}

function shrink<T>(
  gen: Gen<T>,
  property: (value: T) => unknown,
  choices: number[],
  value: T,
  error: unknown,
  budget: { attempts: number; deadline: number },
): { value: T; error: unknown; shrinkSteps: number; shrinkTimedOut: boolean } {
  let best = { choices, value, error };
  let attempts = 0;
  let steps = 0;
  let timedOut = false;
  const outOfBudget = () => {
    if (attempts >= budget.attempts) return true;
    if (Date.now() > budget.deadline) timedOut = true;
    return timedOut;
  };

  // Replay a candidate; adopt it if it still fails and is simpler.
  const tryCandidate = (candidate: number[]): boolean => {
    if (outOfBudget()) return false;
    attempts++;
    const src = makeSource(candidate, null);
    let v: T;
    try { v = gen(src); } catch { return false; }
    const outcome = check(property, v);
    if (!outcome.failed || !simpler(src.used, best.choices)) return false;
    best = { choices: src.used, value: v, error: outcome.error };
    steps++;
    return true;
  };

  let progress = true;
  while (progress && !outOfBudget()) {
    progress = false;

    // 1. Cut everything after position i. Replay past the end yields 0, which
    //    stops every array, so trailing structures become empty.
    for (let i = 0; i < best.choices.length; i++) {
      if (tryCandidate(best.choices.slice(0, i))) { progress = true; break; }
    }

    // 2. Delete runs of choices: drops array elements, operations, ... An
    //    element of a nested structure can use any number of choices, so try
    //    every run length up to 24, then a few larger ones.
    for (const size of DELETE_SIZES) {
      for (let i = 0; i + size <= best.choices.length;) {
        const c = best.choices;
        if (tryCandidate([...c.slice(0, i), ...c.slice(i + size)])) progress = true;
        else i++;
      }
    }

    // 3. Zero runs of choices: resets several related choices at once.
    for (const size of [8, 4, 2]) {
      for (let i = 0; i + size <= best.choices.length; i++) {
        const c = best.choices;
        if (c.slice(i, i + size).every(x => x === 0)) continue;
        if (tryCandidate([...c.slice(0, i), ...new Array(size).fill(0), ...c.slice(i + size)])) progress = true;
      }
    }

    // 4. Lower each choice to the smallest value that still fails (binary search).
    for (let i = 0; i < best.choices.length; i++) {
      let lo = 0;
      while (i < best.choices.length && lo < best.choices[i]) {
        const mid = (lo + best.choices[i]) >>> 1;
        const c = best.choices.slice();
        c[i] = mid;
        if (tryCandidate(c)) progress = true;
        else lo = mid + 1;
      }
    }
  }
  return { value: best.value, error: best.error, shrinkSteps: steps, shrinkTimedOut: timedOut };
}

// ---------------------------------------------------------------------------
// Reporting
// ---------------------------------------------------------------------------

/** JSON that also shows Maps, Sets and undefined. */
export function show(value: unknown): string {
  return JSON.stringify(value, (_key, v) => {
    if (v instanceof Map) return { Map: [...v.entries()] };
    if (v instanceof Set) return { Set: [...v.values()] };
    if (v === undefined) return '<undefined>';
    return v;
  }, 2);
}

function report<T>(cex: Counterexample<T>): string {
  const message = cex.error instanceof Error ? cex.error.message : String(cex.error);
  return [
    `Property failed on run ${cex.run + 1} (seed ${cex.seed}), shrunk in ${cex.shrinkSteps} steps` +
      (cex.shrinkTimedOut ? ' (stopped early: out of time, may not be minimal).' : '.'),
    `Minimal counterexample:`,
    show(cex.value).split('\n').map(line => '  ' + line).join('\n'),
    `Failure: ${message}`,
    `Reproduce: PROP_SEED=${cex.seed} just test_js`,
  ].join('\n');
}
