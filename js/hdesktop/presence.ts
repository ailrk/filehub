/*
 * Presence: who else has this workspace document open, and where they are
 * (which workspace they're showing, which window they have in front).
 *
 * Each tab tells the server where it is: when that changes, and every 25 s so
 * the server knows it's still there (NoodleOS.Server.Presence forgets a tab
 * after a minute). The server answers with everyone, and pushes the list to
 * the others (the PresenceChanged event, see main.ts). Nothing is stored: a
 * closed tab is simply gone.
 *
 * This module keeps the list and makes the avatars; hdesktop/workspace.ts
 * decides where they go (the taskbar, window titlebars, the workspace list).
 */

import * as Client from '../client.js';

export interface Peer {
  /** The tab's own id: a browser's tabs share a session, but each is somewhere. */
  tab: string;
  /** Who it is: the same for one person's tabs and devices. */
  user: string;
  name: string;
  /** e.g. "Firefox on macOS" */
  browser: string;
  /** Their picture's URL, if they uploaded one. */
  avatar?: string | null;
  workspace: string | null;
  window: string | null;
}

/** Where this tab is. `window` only for windows other tabs have too (synced ones). */
export interface Here { workspace: string | null; window: string | null }

const HEARTBEAT_MS = 25_000;
const TAB_KEY = 'noodleos-presence-tab';

let tabId = '';
let where: () => Here = () => ({ workspace: null, window: null });
let onChange: () => void = () => {};
let others: Peer[] = [];
let lastSent = '';
let pending: number | undefined;
let off = false;   // no logins: there's no shared document, and no one to show

/** Start telling the server where this tab is, and call `changed` when the others move. */
export function init(here: () => Here, changed: () => void): void {
  where = here;
  onChange = changed;
  // Kept across a reload, so the reloaded tab is the same one, not a second.
  tabId = read(TAB_KEY) ?? crypto.randomUUID();
  write(TAB_KEY, tabId);
  void send(false);
  setInterval(() => void send(false), HEARTBEAT_MS);
  window.addEventListener('pagehide', () => {
    if (off) return;
    const body = new Blob([JSON.stringify({ tab: tabId, leave: true })], { type: 'application/json' });
    navigator.sendBeacon('/workspace/presence', body);
  });
}

/** This tab went somewhere else (another window in front, another workspace). */
export function moved(): void {
  if (off || !tabId) return;
  // Focus settles over a few events (a window closes, the next takes focus): say it once.
  clearTimeout(pending);
  pending = window.setTimeout(() => {
    if (JSON.stringify(where()) !== lastSent) void send(true);
  }, 150);
}

/** The server's list, pushed when someone else moved. */
export function fromServer(peers: Peer[]): void {
  const next = peers.filter(p => p.tab !== tabId);
  if (JSON.stringify(next) === JSON.stringify(others)) return;
  others = next;
  onChange();
}

/** Everyone else in the document. */
export function peers(): Peer[] { return others; }

async function send(onlyIfChanged: boolean): Promise<void> {
  if (off) return;
  const here = where();
  const key = JSON.stringify(here);
  if (onlyIfChanged && key === lastSent) return;
  lastSent = key;
  try {
    const res = await Client.noodleosFetch('/workspace/presence', {
      method: 'POST',
      headers: { 'Content-Type': 'application/json' },
      body: JSON.stringify({ tab: tabId, ...here }),
    });
    if (!res.ok) return;
    const all = ((await res.json()) as { peers: Peer[] }).peers;
    // Not in the answer ourselves: presence isn't kept here (no logins). Stop asking.
    if (!all.some(p => p.tab === tabId)) { off = true; return; }
    fromServer(all);
  } catch { /* offline: the next heartbeat tries again */ }
}

// ---------------------------------------------------------------------------
// Avatars
// ---------------------------------------------------------------------------

/**
 * A peer as a small circle: their initial, in a colour of their own. The
 * colour is the person's; their tabs and devices are shades of it, so they
 * can be told apart too. `detail` is added to the tooltip: where they are,
 * in words.
 */
export function avatar(peer: Peer, detail = ''): HTMLElement {
  const el = document.createElement('span');
  el.className = 'presence-avatar';
  el.textContent = (peer.name.trim()[0] ?? '?').toUpperCase();
  // Their picture, if they uploaded one, over the initial.
  if (peer.avatar) {
    el.classList.add('has-picture');
    el.style.backgroundImage = `url("${peer.avatar}")`;
  }
  el.style.setProperty('--presence-hue', String((hue(peer.user) + hue(peer.tab) % 36 - 18 + 360) % 360));
  el.title = [peer.name, peer.browser, detail].filter(Boolean).join(' · ');
  el.setAttribute('aria-label', el.title);
  return el;
}

/** Up to `most` avatars, then "+n" for the rest: a stack that stays small. */
export function stack(list: Peer[], detailOf: (p: Peer) => string, most = 3): HTMLElement[] {
  const shown = list.slice(0, most).map(p => avatar(p, detailOf(p)));
  if (list.length > most) {
    const more = document.createElement('span');
    more.className = 'presence-avatar presence-more';
    more.textContent = `+${list.length - most}`;
    more.title = list.slice(most).map(p => [p.name, p.browser].join(' · ')).join('\n');
    shown.push(more);
  }
  return shown;
}

function hue(s: string): number {
  let h = 0;
  for (let i = 0; i < s.length; i++) h = (h * 31 + s.charCodeAt(i)) >>> 0;
  return h % 360;
}

function read(key: string): string | null {
  try { return sessionStorage.getItem(key); } catch { return null; }
}

function write(key: string, value: string): void {
  try { sessionStorage.setItem(key, value); } catch { /* private mode: a new id each load */ }
}
