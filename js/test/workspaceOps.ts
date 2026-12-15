/*
 * Random workspace edits, shared by the doc and sync tests: an `Op` describes
 * an edit, `genOp` picks one that makes sense for a doc, `applyOp` performs it.
 */

import * as Doc from '../workspace/doc.ts';
import type { Stamp, WorkspaceDoc, TableName } from '../workspace/doc.ts';
import { bool, constant, elements, frequency, int, map, tuple, type Gen } from './lib/gen.ts';

export type Op =
  | { t: 'openWindow'; ws: string }
  | { t: 'moveWindow'; id: string; x: number }
  | { t: 'minimize'; id: string; on: boolean }
  | { t: 'pluginState'; id: string; n: number }
  | { t: 'closeWindow'; id: string }
  | { t: 'addWorkspace' }
  | { t: 'renameWorkspace'; id: string; name: string }
  | { t: 'addHLink'; ws: string }
  | { t: 'moveHLink'; id: string; x: number }
  | { t: 'removeHLink'; id: string }
  | { t: 'connect'; from: string; to: string }
  | { t: 'disconnect'; id: string }
  | { t: 'setState'; id: string; key: string; n: number };

const ids = (doc: WorkspaceDoc, table: TableName) => Doc.live(doc, table).map(e => e.id);

/** An edit that makes sense for this doc. */
export function genOp(doc: WorkspaceDoc): Gen<Op> {
  const wins = ids(doc, 'windows');
  const wss = ids(doc, 'workspaces');
  const links = ids(doc, 'hLinks');
  const cables = ids(doc, 'cables');
  const options: [number, Gen<Op>][] = [
    [3, map(elements(...wss), ws => ({ t: 'openWindow', ws }))],
    [1, constant<Op>({ t: 'addWorkspace' })],
    [2, map(elements(...wss), ws => ({ t: 'addHLink', ws }))],
  ];
  if (wins.length > 0) {
    const win = elements(...wins);
    options.push(
      [3, map(tuple(win, int(0, 9)), ([id, x]) => ({ t: 'moveWindow', id, x }))],
      [2, map(tuple(win, bool()), ([id, on]) => ({ t: 'minimize', id, on }))],
      [2, map(tuple(win, int(0, 9)), ([id, n]) => ({ t: 'pluginState', id, n }))],
      [2, map(win, id => ({ t: 'closeWindow', id }))],
      [2, map(tuple(win, win), ([from, to]) => ({ t: 'connect', from, to }))],
      [3, map(tuple(win, elements('a', 'b'), int(0, 9)), ([id, key, n]) => ({ t: 'setState', id, key, n }))],
    );
  }
  if (links.length > 0) {
    options.push(
      [2, map(tuple(elements(...links), int(0, 9)), ([id, x]) => ({ t: 'moveHLink', id, x }))],
      [2, map(elements(...links), id => ({ t: 'removeHLink', id }))],
    );
  }
  if (cables.length > 0) options.push([2, map(elements(...cables), id => ({ t: 'disconnect', id }))]);
  options.push([1, map(tuple(elements(...wss), elements('A', 'B')), ([id, name]) => ({ t: 'renameWorkspace', id, name }))]);
  return frequency(...options);
}

export const geometry = (x: number) => ({ x, y: 0, width: 300, height: 200 });

export function applyOp(doc: WorkspaceDoc, op: Op, s: Stamp): WorkspaceDoc {
  const newId = (kind: string) => `${kind}-${s.replica}-${s.wall}-${s.counter}`;
  switch (op.t) {
    case 'openWindow': return Doc.create(doc, 'windows', newId('w'), {
      meta: { pluginName: 'p', title: 't', workspaceId: op.ws }, geometry: geometry(0), minimized: false, pluginState: null,
    }, s);
    case 'moveWindow': return Doc.update(doc, 'windows', op.id, 'geometry', geometry(op.x), s);
    case 'minimize': return Doc.update(doc, 'windows', op.id, 'minimized', op.on, s);
    case 'pluginState': return Doc.update(doc, 'windows', op.id, 'pluginState', { n: op.n }, s);
    case 'closeWindow': return Doc.remove(doc, 'windows', op.id, s);
    case 'addWorkspace': return Doc.create(doc, 'workspaces', newId('ws'), { name: 'new' }, s);
    case 'renameWorkspace': return Doc.update(doc, 'workspaces', op.id, 'name', op.name, s);
    case 'addHLink': return Doc.create(doc, 'hLinks', newId('h'), {
      target: { workspaceId: op.ws, targetId: 't', path: '/f', clientPath: 'f', mime: 'text/plain', icon: '', mtime: '', atime: '', size: '' },
      position: { x: 0, y: 0 }, label: null,
    }, s);
    case 'moveHLink': return Doc.update(doc, 'hLinks', op.id, 'position', { x: op.x, y: 0 }, s);
    case 'removeHLink': return Doc.remove(doc, 'hLinks', op.id, s);
    case 'connect': {
      const ends = { fromWindowId: op.from, toWindowId: op.to, toPortName: 'in' };
      return Doc.create(doc, 'cables', Doc.cableId(ends), { ends }, s);
    }
    case 'disconnect': return Doc.remove(doc, 'cables', op.id, s);
    case 'setState': return Doc.setWindowState(doc, op.id, op.key, op.n, s);
  }
}
