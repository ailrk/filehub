/*
 * Generates workspace-merge.json: pairs of docs with the result of the
 * TypeScript mergeDocs.
 *
 * The server's merge (noodleos/core/noodleOS/WorkspaceDoc.hs) is tested against
 * this file (noodleos/test/unit/WorkspaceDocSpec.hs), and doc.test.ts checks the file
 * still matches the TypeScript merge. Regenerate after changing the merge:
 *
 *   just gen_merge_fixtures
 *
 * The docs are built to make the two merges disagree if they can: the same
 * registers appear on both sides, stamps come from a tiny pool so they often
 * tie, and values and replica ids use strings that order differently by
 * UTF-16 code unit than by code point. Some registers are malformed.
 */

import * as Doc from '../../workspace/doc.ts';
import type { WorkspaceDoc } from '../../workspace/doc.ts';
import { bool, elements, frequency, map, record, makeSource, type Gen } from '../lib/gen.ts';
import { deriveSeed, splitmix32 } from '../lib/random.ts';
import { jsonValue, trickyString } from '../jsonGen.ts';

const SEED = 20261214;
const CASES = 80;

const TABLES = ['windows', 'windowState'];
const IDS = ['x', '\u{1F600}'];
const FIELDS = ['alive', 'value', '￿'];

const stamp = record({
  wall: elements(0, 1),
  counter: elements(0, 1),
  replica: elements('a', '￿', '\u{1F600}'),
});

const register: Gen<unknown> = frequency<unknown>(
  [9, record({ value: frequency<unknown>([3, jsonValue(1)], [1, trickyString]), stamp })],
  [1, map(jsonValue(0), value => ({ value }))],  // malformed: no stamp
);

/** A doc where each (table, id, field) cell is present with probability 0.8. */
const doc: Gen<unknown> = src => {
  // Every table starts empty (a merge needs them all); TABLES get random entries.
  const out: Record<string, unknown> = { version: 2, ...Object.fromEntries(Doc.TABLE_NAMES.map(n => [n, {}])) };
  for (const table of TABLES) {
    const entries: Record<string, Record<string, unknown>> = {};
    for (const id of IDS) {
      const entry: Record<string, unknown> = {};
      for (const field of FIELDS) if (bool(0.8)(src)) entry[field] = register(src);
      entries[id] = entry;
    }
    out[table] = entries;
  }
  return out;
};

// Both sides only ever see JSON, so round-trip before merging.
const asJson = <T>(x: T): T => JSON.parse(JSON.stringify(x));

const cases = [];
for (let i = 0; i < CASES; i++) {
  const src = makeSource([], splitmix32(deriveSeed(SEED, i)));
  const a = asJson(doc(src)) as WorkspaceDoc;
  const b = asJson(doc(src)) as WorkspaceDoc;
  cases.push({ a, b, merged: asJson(Doc.mergeDocs(a, b)) });
}
console.log(JSON.stringify(cases));
