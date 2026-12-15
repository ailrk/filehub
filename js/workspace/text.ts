/*
 * Shared text: a Fugue sequence CRDT (Weidner, Gentle & Kleppmann, "The Art of
 * the Fugue", 2023) stored in the workspace doc. Pure, like doc.ts.
 *
 * ---------------------------------------------------------------------------
 * Model
 *
 * The characters form a tree. Each character is a left or a right child of
 * another one (or of the start of the text), and the text is the tree read
 * depth-first: a character's left children, then the character, then its right
 * children. Children on the same side are ordered by run id.
 *
 * Inserting between neighbours L and R (adjacent when deleted characters are
 * counted too): become a right child of L if L has none, else a left child of
 * R. R then has no left children, so the new character lands exactly between
 * them. Concurrent inserts at one place become siblings, and each one's later
 * characters hang below its first, so two people typing at the same spot get
 * their words one after the other, not mixed letter by letter.
 *
 * Storage (doc.ts):
 *   textRuns     text inserted in one go. Its first character has an explicit
 *                parent and side; each later one is the right child of the one
 *                before it, ahead of any explicit right children. Typing on
 *                at the end of a run this replica made appends to it, so a
 *                typed paragraph is one entry, not one per keystroke.
 *   textDeletes  ranges of deleted characters. Deleted characters stay in the
 *                tree (they still anchor their neighbours); they're just not shown.
 *
 * Runs never move and deletions are never undone, so the ordinary key-by-key
 * merge of doc.ts merges texts too: the server stores them without knowing
 * they are text. A run's `text` register only grows, and only its own replica
 * writes it, so its latest stamp always holds the longest text.
 * ---------------------------------------------------------------------------
 */

import * as Doc from './doc.ts';
import type { CharId, Stamp, TextOwner, TextRunFields, WorkspaceDoc } from './doc.ts';

/** A character of the text, in order. Deleted ones are kept: they anchor inserts. */
export interface Char extends CharId {
  ch: string;
  deleted: boolean;
}

export interface Layout {
  /** Every character in text order, deleted ones included. */
  chars: Char[];
  /** The text as shown. */
  text: string;
}

type Run = { id: string } & TextRunFields;

const ROOT = '';
const key = (c: CharId | null) => c ? `${c.offset}@${c.run}` : ROOT;

/** Unique per stamp, and says which replica made the run. */
const runIdOf = (stamp: Stamp) => `${stamp.wall}.${stamp.counter}@${stamp.replica}`;
const madeBy = (runId: string, replica: string) => runId.endsWith(`@${replica}`);

// ---------------------------------------------------------------------------
// Reading
// ---------------------------------------------------------------------------

export function layout(doc: WorkspaceDoc, owner: TextOwner): Layout {
  const sameOwner = (o: TextOwner) => o.windowId === owner.windowId && o.key === owner.key;
  const runs = new Map<string, Run>();
  for (const id of Object.keys(doc.textRuns)) {
    const run = Doc.get(doc, 'textRuns', id);
    if (run && sameOwner(run.owner)) runs.set(id, run);
  }
  const deleted = new Set<string>();
  for (const id of Object.keys(doc.textDeletes)) {
    const del = Doc.get(doc, 'textDeletes', id);
    if (!del || !sameOwner(del.owner)) continue;
    for (const { run, from, to } of del.ranges) {
      for (let offset = from; offset < to; offset++) deleted.add(key({ run, offset }));
    }
  }

  // Explicit children of each character, by side, sorted by run id. A run whose
  // parent is missing (only in damaged docs) starts at the root.
  const children = new Map<string, { left: string[]; right: string[] }>();
  const exists = (c: CharId | null) => !c || (c.offset >= 0 && c.offset < (runs.get(c.run)?.text.length ?? 0));
  for (const run of [...runs.values()].sort((a, b) => cmp(a.id, b.id))) {
    const parent = exists(run.origin.parent) ? key(run.origin.parent) : ROOT;
    const slot = children.get(parent) ?? { left: [], right: [] };
    slot[run.origin.side === 'left' ? 'left' : 'right'].push(run.id);
    children.set(parent, slot);
  }

  // Depth-first, with an explicit stack: a long run is a long chain of right children.
  const chars: Char[] = [];
  type Frame = { visit: CharId } | { emit: CharId };
  const stack: Frame[] = [];
  const pushChildren = (ids: string[] | undefined) => {
    for (const id of [...(ids ?? [])].reverse()) stack.push({ visit: { run: id, offset: 0 } });
  };
  pushChildren(children.get(ROOT)?.right);
  pushChildren(children.get(ROOT)?.left);
  while (stack.length > 0) {
    const frame = stack.pop()!;
    if ('emit' in frame) {
      const c = frame.emit;
      chars.push({ ...c, ch: runs.get(c.run)!.text[c.offset], deleted: deleted.has(key(c)) });
      continue;
    }
    const c = frame.visit;
    const slot = children.get(key(c));
    pushChildren(slot?.right);
    if (c.offset + 1 < runs.get(c.run)!.text.length) stack.push({ visit: { run: c.run, offset: c.offset + 1 } });
    stack.push({ emit: c });
    pushChildren(slot?.left);
  }
  return { chars, text: chars.filter(c => !c.deleted).map(c => c.ch).join('') };
}

export const text = (doc: WorkspaceDoc, owner: TextOwner): string => layout(doc, owner).text;

/**
 * Where caret `index` of the text in `before` is in `after`: still right after
 * the same character, wherever other edits moved it (or where it was, if deleted).
 */
export function moveIndex(before: Layout, after: Layout, index: number): number {
  const shown = before.chars.filter(c => !c.deleted);
  if (index <= 0 || shown.length === 0) return 0;
  const anchor = key(shown[Math.min(index, shown.length) - 1]);
  let visible = 0;
  for (const c of after.chars) {
    if (!c.deleted) visible++;
    if (key(c) === anchor) return visible;
  }
  return Math.min(index, after.text.length);
}

// ---------------------------------------------------------------------------
// Edits
// ---------------------------------------------------------------------------

/** Make the text `value`, changing only the part that differs (one replaced span). */
export function setText(doc: WorkspaceDoc, owner: TextOwner, value: string, stamp: Stamp): WorkspaceDoc {
  const current = text(doc, owner);
  let start = 0;
  while (start < current.length && start < value.length && current[start] === value[start]) start++;
  let end = 0;
  while (end < current.length - start && end < value.length - start &&
         current[current.length - 1 - end] === value[value.length - 1 - end]) end++;
  const removed = remove(doc, owner, start, current.length - end, stamp);
  return insert(removed, owner, start, value.slice(start, value.length - end), stamp);
}

/** Insert `str` so that it starts at index `index` of the shown text. */
export function insert(doc: WorkspaceDoc, owner: TextOwner, index: number, str: string, stamp: Stamp): WorkspaceDoc {
  if (str === '') return doc;
  const { chars } = layout(doc, owner);
  const shown = chars.filter(c => !c.deleted);
  const left = index > 0 ? shown[Math.min(index, shown.length) - 1] : null;
  const leftAt = left ? chars.findIndex(c => c.run === left.run && c.offset === left.offset) : -1;
  const right = chars[leftAt + 1] ?? null;

  // Has `left` any right child? Either the next character of its run, or a
  // run hanging off it; if so, that's what comes right after it.
  const run = left ? Doc.get(doc, 'textRuns', left.run)! : null;
  const lastOfRun = !run || left!.offset === run.text.length - 1;
  const hasRightChild = !lastOfRun || Object.keys(doc.textRuns).some(id => {
    const r = Doc.get(doc, 'textRuns', id);
    return !!r && r.origin.side === 'right' && key(r.origin.parent) === key(left) &&
      r.owner.windowId === owner.windowId && r.owner.key === owner.key;
  });

  if (left && run && lastOfRun && !hasRightChild && madeBy(left.run, stamp.replica)) {
    return Doc.update(doc, 'textRuns', left.run, 'text', run.text + str, stamp);
  }
  const origin: TextRunFields['origin'] = hasRightChild && right
    ? { parent: { run: right.run, offset: right.offset }, side: 'left' }
    : { parent: left && { run: left.run, offset: left.offset }, side: 'right' };
  return Doc.create(doc, 'textRuns', runIdOf(stamp), { owner, origin, text: str }, stamp);
}

/** Delete indices [from, to) of the shown text. */
export function remove(doc: WorkspaceDoc, owner: TextOwner, from: number, to: number, stamp: Stamp): WorkspaceDoc {
  const gone = layout(doc, owner).chars.filter(c => !c.deleted).slice(Math.max(0, from), Math.max(0, to));
  if (gone.length === 0) return doc;
  const ranges: { run: string; from: number; to: number }[] = [];
  for (const c of gone) {
    const last = ranges[ranges.length - 1];
    if (last && last.run === c.run && last.to === c.offset) last.to++;
    else ranges.push({ run: c.run, from: c.offset, to: c.offset + 1 });
  }
  return Doc.create(doc, 'textDeletes', runIdOf(stamp), { owner, ranges }, stamp);
}

function cmp(a: string, b: string): number {
  return a < b ? -1 : a > b ? 1 : 0;
}
