/*
 * Settings → Debug: what this browser keeps and a way to clear it, the
 * workspace sync log, the JavaScript plugins this page loaded with their
 * problems, and for an admin the programs the server runs (backend and auth
 * plugins): whether each still answers, and what they last said.
 */

import * as Client from '../client.js';
import * as Debug from '../debug.js';
import * as PluginLog from '../pluginLog.js';
import { esc, makeTabs } from '../widget.js';

export interface Deps {
  /** Forget the workspace kept in this browser, and stop syncing it. */
  clearWorkspace(): Promise<void>;
}

/** Draw the panel into `host`. The result stops what it listens to. */
export function mount(host: HTMLElement, deps: Deps): () => void {
  const sync = syncLogTab();
  const plugins = pluginsTab();
  const backends = backendPluginsTab();
  host.replaceChildren(makeTabs([
    { label: 'State', content: stateTab(deps) },
    { label: 'Workspace sync log', content: sync.el },
    { label: 'Plugins', content: plugins.el },
    { label: 'Backend plugins', content: backends.el },
  ]));
  return () => { sync.stop(); plugins.stop(); backends.stop(); };
}

const clock = (at: number | string) => new Date(at).toISOString().slice(11, 23);

function panel(): HTMLElement {
  const el = document.createElement('div');
  el.className = 'debug-tab-panel';
  return el;
}

/** `before`: markup put before the value (a mark), as it is. */
function row(key: string, value: string, before = ''): string {
  return `<div class="debug-state-row"><span class="debug-state-key">${esc(key)}</span><span class="debug-state-val">${before}${esc(value)}</span></div>`;
}

function block(label: string, rows: string[]): string {
  const body = rows.length ? rows.join('') : '<div class="debug-state-empty">(empty)</div>';
  return `<div class="debug-state-block"><div class="debug-window-section-label">${esc(label)}</div>${body}</div>`;
}

// ---------------------------------------------------------------------------
// State: what this browser keeps
// ---------------------------------------------------------------------------

function stored(): string {
  const short = (v: string, most: number) => v.length > most ? `${v.length} chars` : v;
  const cookies = document.cookie.split(';').map(c => c.trim()).filter(Boolean).map(c => {
    const eq = c.indexOf('=');
    return eq >= 0 ? row(c.slice(0, eq), c.slice(eq + 1)) : row(c, '');
  });
  return block('cookies', cookies)
    + block('sessionStorage', Object.entries(sessionStorage).map(([k, v]) => row(k, short(v, 80))))
    + block('localStorage', Object.keys(localStorage).map(k => row(k, short(localStorage.getItem(k) ?? '', 60))));
}

function stateTab(deps: Deps): HTMLElement {
  const el = panel();
  const shown = document.createElement('div');
  shown.innerHTML = stored();

  const logout = () => fetch('/logout', { method: 'POST' }).catch(() => { /* gone already */ });
  /** A red button that does something, says so, and shows what's left. */
  const button = (label: string, done: string, act: () => void | Promise<void>): HTMLElement => {
    const btn = document.createElement('button');
    btn.className = 'btn btn-danger debug-btn';
    btn.textContent = label;
    btn.onclick = async () => { await act(); btn.textContent = done; shown.innerHTML = stored(); };
    return btn;
  };
  const section = (label: string, ...buttons: HTMLElement[]): HTMLElement => {
    const s = document.createElement('div');
    s.className = 'debug-window-section';
    s.innerHTML = `<div class="debug-window-section-label">${esc(label)}</div>`;
    const actions = document.createElement('div');
    actions.className = 'debug-window-actions';
    actions.append(...buttons);
    s.append(actions);
    return s;
  };
  const separator = () => { const sep = document.createElement('div'); sep.className = 'debug-window-sep'; return sep; };

  el.append(
    shown,
    separator(),
    section('Clear individual stores',
      button('localStorage', 'cleared ✓', () => localStorage.clear()),
      button('sessionStorage', 'cleared ✓', () => sessionStorage.clear()),
      button('cookies', 'cleared ✓', () => {
        for (const c of document.cookie.split(';')) {
          document.cookie = `${c.split('=')[0].trim()}=;expires=Thu, 01 Jan 1970 00:00:00 GMT;path=/`;
        }
      }),
      button('logout', 'done ✓', async () => { await logout(); Client.markSessionExpired(); })),
    separator(),
    section('Tabula rasa: clears everything and reloads',
      button('Tabula rasa', '…', async () => {
        await deps.clearWorkspace();
        localStorage.clear();
        sessionStorage.clear();
        await logout();
        window.location.href = '/';
      })));
  return el;
}

// ---------------------------------------------------------------------------
// Workspace sync log
// ---------------------------------------------------------------------------

const DIRECTION: Record<Debug.SyncDir, string> = { send: '→', recv: '←', event: '⚡' };

function syncLogTab(): { el: HTMLElement; stop(): void } {
  const el = panel();
  const log = document.createElement('div');
  log.className = 'debug-sync-log';
  const line = (e: Debug.SyncLogEntry): HTMLElement => {
    const r = document.createElement('div');
    r.className = `debug-sync-row debug-sync-${e.dir}`;
    r.innerHTML = `<span class="debug-sync-time">${esc(clock(e.ts))}</span><span class="debug-sync-dir">${DIRECTION[e.dir]}</span>`
      + `<span class="debug-sync-label">${esc(e.label)}</span><span class="debug-sync-detail">${esc(e.detail)}</span>`;
    return r;
  };
  const entries = Debug.getSyncLog();
  if (entries.length) log.append(...entries.map(line));
  else log.innerHTML = '<div class="debug-sync-log-empty">No sync events recorded yet.</div>';
  el.append(log);

  const stop = Debug.onSyncLog(e => {
    const atBottom = log.scrollHeight - log.scrollTop <= log.clientHeight + 4;
    log.querySelector('.debug-sync-log-empty')?.remove();
    log.append(line(e));
    if (atBottom) log.scrollTop = log.scrollHeight;
  });
  return { el, stop };
}

// ---------------------------------------------------------------------------
// Plugins: the JavaScript this page loaded
// ---------------------------------------------------------------------------

function pluginsTab(): { el: HTMLElement; stop(): void } {
  const el = panel();
  const loaded = document.createElement('div');
  loaded.className = 'debug-window-section';
  const problems = document.createElement('div');
  problems.className = 'debug-sync-log debug-plugin-problems';
  const label = document.createElement('div');
  label.className = 'debug-window-section-label';
  label.textContent = 'JavaScript plugin problems (newest last; click one for the stack)';

  const drawLoaded = () => {
    const js = window.noodleos?._jsPlugins ?? [];
    loaded.innerHTML = block(`JavaScript plugins loaded here (${js.length})`, js.map(p => {
      const adds = [p.node && 'node', p.desktop && 'desktop', p.contextMenu?.length && 'menu', p.toolbar?.length && 'toolbar', p.viewer?.length && 'viewer']
        .filter(Boolean).join(', ');
      return row(p.name, `${p._file ?? ''}${adds ? ' · ' + adds : ''}`);
    }));
  };
  const problem = (p: PluginLog.PluginProblem): HTMLElement => {
    const r = document.createElement('details');
    r.className = 'debug-sync-row debug-plugin-problem';
    r.innerHTML = `<summary><span class="debug-sync-time">${esc(clock(p.at))}</span><span class="debug-sync-dir">${esc(p.phase)}</span>`
      + `<span class="debug-sync-label">${esc([p.plugin, p.file].filter(Boolean).join(' · ') || '?')}</span>`
      + `<span class="debug-sync-detail">${esc(p.message)}</span></summary>`
      + (p.stack ? `<pre class="debug-plugin-stack">${esc(p.stack)}</pre>` : '');
    return r;
  };
  const all = PluginLog.getProblems();
  if (all.length) problems.append(...all.map(problem));
  else problems.innerHTML = '<div class="debug-sync-log-empty">No JavaScript plugin problems.</div>';
  drawLoaded();
  el.append(loaded, label, problems);

  const stop = PluginLog.onProblem(p => {
    problems.querySelector('.debug-sync-log-empty')?.remove();
    problems.append(problem(p));
    drawLoaded();
  });
  return { el, stop };
}

// ---------------------------------------------------------------------------
// Backend plugins: the programs the server runs
// ---------------------------------------------------------------------------

interface Program {
  name: string; kind: 'backend' | 'auth'; label: string; running: boolean;
  /** Seconds since it last answered the server's heartbeat (asked every 10 s); null: not yet. */
  answered: number | null;
}

interface Programs {
  plugins: Program[];
  log: { at: string; line: string }[];
}

/** Two heartbeats missed: it's running, but busy with something long, or stuck. */
const STUCK_AFTER_S = 25;

/** The dot beside it: green answering, amber running but quiet, red not running. */
function mark(p: Program): string {
  const state = !p.running ? 'down' : p.answered !== null && p.answered <= STUCK_AFTER_S ? 'up' : 'quiet';
  return `<span class="debug-health" data-state="${state}"></span>`;
}

function health(p: Program): string {
  if (!p.running) return 'not running: it stopped, or is starting again';
  if (p.answered === null) return 'running · no heartbeat answered yet';
  return p.answered <= STUCK_AFTER_S ? `alive · answered ${p.answered} s ago`
    : `running, but not answering (busy, or stuck): last heartbeat answered ${p.answered} s ago`;
}

/**
 * They fail on the server, not in this page, so what went wrong is in their
 * log there. Only an admin is told.
 */
function backendPluginsTab(): { el: HTMLElement; stop(): void } {
  const el = panel();
  const draw = async () => {
    const res = await Client.noodleosFetch('/admin/plugins').catch(() => null);
    if (!res?.ok) {
      el.innerHTML = '<div class="debug-sync-log-empty">Only an admin sees the programs the server runs.</div>';
      return;
    }
    const { plugins, log } = await res.json() as Programs;
    const said = log.map(l =>
      `<div class="debug-sync-row"><span class="debug-sync-time">${esc(clock(l.at))}</span><span class="debug-sync-detail">${esc(l.line)}</span></div>`);
    el.innerHTML = block(`backend and auth plugins (${plugins.length})`,
        plugins.map(p => row(`${p.name} (${p.kind} plugin)`, `${p.label} · ${health(p)}`, mark(p))))
      + '<div class="debug-window-section-label">what they last said (newest last)</div>'
      + `<div class="debug-sync-log">${said.join('') || '<div class="debug-sync-log-empty">Nothing yet.</div>'}</div>`;
  };
  void draw();
  // The server asks each one every 10 s whether it's there: look again as often.
  const again = setInterval(() => void draw(), 10_000);
  return { el, stop: () => clearInterval(again) };
}
