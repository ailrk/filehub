/*
 * The code of the plugins added in Settings, as an editor gets it.
 *
 * A script is known by the hash of its content: "Edit" on a plugin's card
 * names the plugin and the hash of its code, and the code with that hash is
 * what's fetched. Saving says which hash the edit started from, so the server
 * can refuse to save over code someone else saved meanwhile
 * (settingsUpdateJsPlugin in NoodleOS.Server.Settings).
 *
 * Which editor opens it is the person's choice: any plugin that opens the
 * kind 'plugin-script' (see "Opening something with another plugin" in
 * pluginUI.ts); scriptEditor.ts is the one built in.
 */

import * as Client from '../client.js';
import * as Balloon from '../widget.js';
import * as Home from './home.js';
import * as PluginList from './pluginList.js';
import * as Plugins from './pluginLaunch.js';
import * as PluginUI from './pluginUI.js';
import * as Workspace from './workspace.js';

export const KIND = 'plugin-script';

/** What an opener of 'plugin-script' is given. */
export interface PluginScript {
  /** The plugin's name in Settings; for code that isn't one added there, what it's called. */
  readonly name: string;
  /** Only to be read (a file's plugin, or part of noodleOS): `run` and `save` refuse. */
  readonly readOnly: boolean;
  /** The hash of the code as last opened or saved here; '' for code that's only read. */
  hash: string;
  source: string;
  /** Run this code in this page only, in place of the plugin's own, and show what it adds. Nothing is saved. */
  run(source: string): void;
  /** Make this the plugin's code, for everyone. Rejects with why, if it can't be. */
  save(source: string): Promise<void>;
}

const url = (name: string, rest = '') => `/settings/js-plugins/${encodeURIComponent(name)}${rest}`;

/**
 * "Edit" on a plugin's row opens the code with that hash in the editor chosen;
 * "View code" opens what can only be read: a plugin file's code as the page
 * ran it (`data-view-file`), or a part of noodleOS by its URL (`data-view-url`).
 */
export function register(): void {
  document.addEventListener('click', e => {
    const btn = (e.target as Element).closest<HTMLElement>('[data-edit-plugin], [data-view-file], [data-view-url]');
    if (!btn) return;
    if (btn.dataset.editPlugin !== undefined) void edit(btn.dataset.editPlugin, btn.dataset.hash!);
    else if (btn.dataset.viewFile !== undefined) viewFile(btn.dataset.viewFile);
    else void viewUrl(btn.dataset.name ?? '', btn.dataset.viewUrl!);
  });
}

const cant = (what: string, why: string) => Balloon.pushBalloon({ kind: 'ErrorMsg', msg: `Can't open ${what}: ${why}`, duration: 5000 });

/** A plugin file's code, as this page ran it: to read. */
export function viewFile(file: string): void {
  const source = window.noodleos?._sources[file];
  if (source === undefined) cant(file, "this page didn't load it");
  else PluginUI.open(KIND, readOnly(file, source));
}

async function viewUrl(name: string, at: string): Promise<void> {
  const res = await fetch(at).catch(() => null);
  if (res?.ok) PluginUI.open(KIND, readOnly(name, await res.text()));
  else cant(name, res ? `${res.status}` : 'no answer');
}

function readOnly(name: string, source: string): PluginScript {
  const refuse = () => { throw new Error(`"${name}" can only be read`); };
  return { name, readOnly: true, hash: '', source, run: refuse, save: async () => refuse() };
}

async function edit(name: string, hash: string): Promise<void> {
  const res = await Client.noodleosFetch(url(name, `/versions/${hash}`)).catch(() => null);
  if (res?.ok) PluginUI.open(KIND, script(name, hash, await res.text()));
  else cant(`"${name}"`, res ? await res.text() : 'no answer');
}

function script(name: string, hash: string, source: string): PluginScript {
  const file = fileOf(name);
  const it: PluginScript = {
    name, readOnly: false, hash, source,
    run: code => load(file, code, true),
    async save(code) {
      const res = await Client.noodleosFetch(url(name), {
        method: 'PUT',
        headers: { 'Content-Type': 'application/json' },
        body: JSON.stringify({ base: it.hash, source: code }),
      });
      if (!res.ok) throw new Error(await res.text() || `It wasn't saved (${res.status})`);
      it.hash = ((await res.json()) as { hash: string }).hash;
      it.source = code;
      load(file, code, false);
      saved(file, it.hash);
    },
  };
  return it;
}

/** How pages name a plugin added in Settings (addedJsKey in NoodleOS/Plugin.hs), found on its card. */
function fileOf(name: string): string {
  const card = [...document.querySelectorAll<HTMLElement>('[data-js-file]')]
    .find(c => c.querySelector<HTMLElement>('[data-edit-plugin]')?.dataset.editPlugin === name);
  return card?.dataset.jsFile ?? `added/${name.toLowerCase().replace(/[^\p{L}\p{N}]/gu, '-')}`;
}

/**
 * Run a plugin file's code in place of what that file registered before.
 * Windows the old code had open are closed and opened again by the new;
 * `show` also opens what it adds to the desktop, so a change can be seen.
 */
function load(file: string, source: string, show: boolean): void {
  const fh = window.noodleos;
  if (!fh) return;
  const before = fh._jsPlugins.filter(p => p._file === file).map(p => p.name);
  fh._jsPlugins = fh._jsPlugins.filter(p => p._file !== file);
  const wereOpen = new Set(before.filter(Workspace.closePluginWindows));
  fh._loadPlugin(file, source);   // a failure is reported by the loader (pluginLog.ts)
  Workspace.rerender();
  Home.refresh();
  PluginList.render();
  for (const tool of Plugins.desktopTools()) {
    const theirs = fh._jsPlugins.some(p => p._file === file && p.name === tool.pluginName);
    // Run, not launched: launching would find the window that's still closing.
    if (theirs && (show || wereOpen.has(tool.pluginName))) tool.run();
  }
}

/** The plugin's card in Settings, if it's open, now names the new code. */
function saved(file: string, hash: string): void {
  const card = document.querySelector<HTMLElement>(`[data-js-file="${CSS.escape(file)}"]`);
  const edit = card?.querySelector<HTMLElement>('[data-edit-plugin]');
  if (edit) edit.dataset.hash = hash;
  const shown = card?.querySelector('.plugin-item-header .plugin-hash');
  if (shown) shown.textContent = hash.slice(0, 10);
  // Its versions are asked for again when next looked at.
  card?.querySelector<HTMLDetailsElement>('.plugin-versions')?.removeAttribute('open');
}
