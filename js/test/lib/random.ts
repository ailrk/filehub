/*
 * Seeded randomness for tests. Same seed, same numbers, so every failure can be
 * reproduced exactly.
 */

/** splitmix32: tiny, fast, and good enough for test data. Returns uint32s. */
export function splitmix32(seed: number): () => number {
  let state = seed >>> 0;
  return () => {
    state = (state + 0x9e3779b9) >>> 0;
    let z = state;
    z = Math.imul(z ^ (z >>> 16), 0x85ebca6b) >>> 0;
    z = Math.imul(z ^ (z >>> 13), 0xc2b2ae35) >>> 0;
    return (z ^ (z >>> 16)) >>> 0;
  };
}

/** Derive an independent seed for run `n` of a test from its master seed. */
export function deriveSeed(master: number, n: number): number {
  return splitmix32((master ^ Math.imul(n + 1, 0x27d4eb2d)) >>> 0)();
}

export function freshSeed(): number {
  return (Date.now() ^ Math.floor(Math.random() * 0x100000000)) >>> 0;
}
