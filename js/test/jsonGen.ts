/*
 * Random JSON values with the awkward cases: strings that order differently
 * by UTF-16 code unit than by code point (an emoji vs U+FFFF), non-ASCII,
 * floats, nesting. Used to check compareJson and to build the merge fixtures
 * that the Haskell server must agree with.
 */

import { array, bool, chain, constant, elements, frequency, map, record, tuple, type Gen } from './lib/gen.ts';
import type { Stamp } from '../workspace/doc.ts';

/** '￿' > '\u{1F600}' in JavaScript (UTF-16), but < by code point. */
export const trickyString: Gen<string> = elements('', 'a', 'b', 'ab', 'é', '￿', '\u{1F600}', 'a\u{1F600}');

export const jsonNumber: Gen<number> = elements(0, 1, -1, 2, 0.5, -2.25, 1e21, 123456789);

export function jsonValue(depth = 2): Gen<unknown> {
  const leaf = frequency<unknown>(
    [1, constant(null)],
    [1, bool()],
    [2, jsonNumber],
    [2, trickyString],
  );
  if (depth === 0) return leaf;
  return frequency<unknown>(
    [4, leaf],
    [1, array(jsonValue(depth - 1), { max: 3 })],
    [1, map(array(tuple(trickyString, jsonValue(depth - 1)), { max: 3 }), pairs => Object.fromEntries(pairs))],
  );
}

export const stampGen: Gen<Stamp> = record<Stamp>({
  wall: elements(0, 1, 2),
  counter: elements(0, 1),
  replica: trickyString,
});

/** A register, sometimes malformed (no stamp, or a stamp of the wrong shape). */
export function registerGen(depth = 2): Gen<unknown> {
  return frequency<unknown>(
    [8, record({ value: jsonValue(depth), stamp: stampGen })],
    [1, map(jsonValue(depth), value => ({ value }))],
    [1, map(jsonValue(depth), value => ({ value, stamp: { wall: 'x' } }))],
  );
}

export interface RichDocSize { entries: number; registers: number; depth: number }

/** A doc built from raw registers, with rich values and clashing stamps. */
export function richDocOf({ entries, registers, depth }: RichDocSize): Gen<unknown> {
  const entry = map(array(tuple(elements('alive', 'meta', 'value', 'extra'), registerGen(depth)), { max: registers }),
    pairs => Object.fromEntries(pairs));
  const table = map(array(tuple(elements('x', 'y', '\u{1F600}'), entry), { max: entries }), pairs => Object.fromEntries(pairs));
  return chain(tuple(table, table, table, table, table, table), ([workspaces, windows, hLinks, cables, windowState, toolIcons]) =>
    constant({ version: 2, workspaces, windows, hLinks, cables, windowState, toolIcons }));
}

export const richDoc: Gen<unknown> = richDocOf({ entries: 3, registers: 3, depth: 2 });
