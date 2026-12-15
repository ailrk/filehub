/*
 * Generators: functions that build a random value out of a stream of choices.
 *
 * A generator never touches a random number generator directly. It asks its
 * Source for choices, each a whole number in [0, n). The Source either makes
 * fresh random choices or replays a recorded list. That is what makes shrinking
 * generic (see prop.ts): to get a smaller value, we edit the recorded list
 * (delete entries, lower them) and run the generator again.
 *
 * Every generator is written so that smaller choices give simpler values:
 * choice 0 means the low end of a range, the first option, or "stop" for arrays.
 * Shrinking pushes choices towards 0, so values shrink towards those.
 */

export interface Source {
  /** A choice in [0, n). */
  choose(n: number): number;
}

export type Gen<T> = (src: Source) => T;

/**
 * A Source that replays `recorded` first, then falls back to `fresh` (random)
 * or to 0 when replaying only. `used` lists every choice actually made, which is
 * the exact recording of the value produced.
 */
export function makeSource(recorded: readonly number[], fresh: (() => number) | null): Source & { used: number[] } {
  const used: number[] = [];
  return {
    used,
    choose(n: number): number {
      if (n <= 1) return 0;  // nothing to choose; don't record it
      const i = used.length;
      const raw = i < recorded.length ? recorded[i] : fresh ? fresh() : 0;
      const choice = raw % n;
      used.push(choice);
      return choice;
    },
  };
}

// ---------------------------------------------------------------------------
// Primitives
// ---------------------------------------------------------------------------

export const constant = <T>(value: T): Gen<T> => () => value;

/** Integer in [lo, hi]. Shrinks towards lo. */
export const int = (lo: number, hi: number): Gen<number> =>
  src => lo + src.choose(hi - lo + 1);

const BOOL_RESOLUTION = 1000;

/** true with probability `pTrue`. Shrinks towards false. */
export const bool = (pTrue = 0.5): Gen<boolean> =>
  src => src.choose(BOOL_RESOLUTION) >= Math.round((1 - pTrue) * BOOL_RESOLUTION);

/** One of the given values. Shrinks towards the first. */
export const elements = <T>(...values: T[]): Gen<T> =>
  src => values[src.choose(values.length)];

/** Run one of the given generators. Shrinks towards the first. */
export const oneOf = <T>(...gens: Gen<T>[]): Gen<T> =>
  src => gens[src.choose(gens.length)](src);

/** Pick a generator with probability proportional to its weight. Shrinks towards the first. */
export function frequency<T>(...options: [weight: number, gen: Gen<T>][]): Gen<T> {
  const total = options.reduce((sum, [w]) => sum + w, 0);
  return src => {
    let pick = src.choose(total);
    for (const [weight, gen] of options) {
      if (pick < weight) return gen(src);
      pick -= weight;
    }
    return options[options.length - 1][1](src);
  };
}

// ---------------------------------------------------------------------------
// Combinators
// ---------------------------------------------------------------------------

export const map = <A, B>(gen: Gen<A>, f: (a: A) => B): Gen<B> =>
  src => f(gen(src));

/** Use a generated value to choose the next generator. */
export const chain = <A, B>(gen: Gen<A>, f: (a: A) => Gen<B>): Gen<B> =>
  src => f(gen(src))(src);

export function tuple<T extends unknown[]>(...gens: { [K in keyof T]: Gen<T[K]> }): Gen<T> {
  return src => gens.map(g => g(src)) as T;
}

export function record<T extends object>(fields: { [K in keyof T]: Gen<T[K]> }): Gen<T> {
  return src => {
    const out = {} as T;
    for (const key of Object.keys(fields) as (keyof T)[]) out[key] = fields[key](src);
    return out;
  };
}

export interface ArrayOptions { min?: number; max?: number; pMore?: number }

/**
 * An array of `min`..`max` elements. Before each optional element we draw
 * "one more?", so deleting that choice and its element's choices removes exactly
 * one element. This is why arrays shrink cleanly.
 */
export function array<T>(gen: Gen<T>, { min = 0, max = 12, pMore = 0.75 }: ArrayOptions = {}): Gen<T[]> {
  const more = bool(pMore);
  return src => {
    const out: T[] = [];
    while (out.length < min) out.push(gen(src));
    while (out.length < max && more(src)) out.push(gen(src));
    return out;
  };
}

/**
 * Generate step by step with access to the state so far, e.g. operations that
 * must refer to things created earlier. `step` returns the next state, or null
 * to stop. Shrinks like an array of steps.
 */
export function unfold<S>(init: S, step: (state: S) => Gen<S | null>, opts: ArrayOptions = {}): Gen<S> {
  const { max = 20, pMore = 0.85 } = opts;
  const more = bool(pMore);
  return src => {
    let state = init;
    for (let i = 0; i < max && more(src); i++) {
      const next = step(state)(src);
      if (next === null) break;
      state = next;
    }
    return state;
  };
}
