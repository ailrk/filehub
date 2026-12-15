/*
 * Exhaustive enumeration for small cases: instead of sampling message orders,
 * try every one. Within these bounds it is a proof, not a sample.
 */

/** Every ordering of `items`. n! results. */
export function* permutations<T>(items: readonly T[]): Generator<T[]> {
  if (items.length <= 1) { yield [...items]; return; }
  for (let i = 0; i < items.length; i++) {
    const rest = [...items.slice(0, i), ...items.slice(i + 1)];
    for (const perm of permutations(rest)) yield [items[i], ...perm];
  }
}

/** Every merge of the sequences that keeps each sequence's own order. */
export function* interleavings<T>(seqs: readonly (readonly T[])[]): Generator<T[]> {
  const live = seqs.filter(s => s.length > 0);
  if (live.length === 0) { yield []; return; }
  for (let i = 0; i < live.length; i++) {
    const [head, ...tail] = live[i];
    const rest = live.map((s, j) => (j === i ? tail : s));
    for (const sub of interleavings(rest)) yield [head, ...sub];
  }
}

/** Every combination: one element from each list. */
export function* product<T>(lists: readonly (readonly T[])[]): Generator<T[]> {
  if (lists.length === 0) { yield []; return; }
  const [first, ...rest] = lists;
  for (const x of first) for (const tail of product(rest)) yield [x, ...tail];
}

/**
 * Every way a network could deliver `items`: each item arrives 1..maxCopies
 * times, in any order. Copies of the same item are interchangeable, so each
 * distinct sequence is produced once.
 */
export function* deliveries<T>(items: readonly T[], maxCopies = 2): Generator<T[]> {
  const copyOptions = items.map(() => Array.from({ length: maxCopies }, (_, k) => k + 1));
  for (const counts of product(copyOptions)) yield* arrangements(items, counts);
}

function* arrangements<T>(items: readonly T[], counts: number[]): Generator<T[]> {
  if (counts.every(c => c === 0)) { yield []; return; }
  for (let i = 0; i < items.length; i++) {
    if (counts[i] === 0) continue;
    counts[i]--;
    for (const rest of arrangements(items, counts)) yield [items[i], ...rest];
    counts[i]++;
  }
}
