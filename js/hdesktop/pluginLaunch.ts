/*
 * Running plugins, and the plugins' entries as the desktop sees them.
 *
 * Plugins come from two places: TOML config (`noodleosPlugins`, sent with the
 * page) and JS files (`window.noodleos._jsPlugins`). Each entry says what it
 * acts on:
 *
 *   - a file entry (mime = "image/", ...): in the menu of a matching file
 *   - a space entry (mime = ""): in the menu of an empty spot; it isn't about
 *     any file. Node plugins are always space entries.
 *   - a desktop tool: an icon on the Home desktop. It has one instance: a
 *     click focuses the tool's open window if there is one.
 */

import * as Client from '../client.js';
import * as Workspace from './workspace.js';
import { createPluginUI } from './pluginUI.js';
import * as NodeGraph from './nodeGraph.js';
import * as PluginLog from '../pluginLog.js';

export type EntryAction = { type: 'url'; value: string } | { type: 'script'; value: string };
interface TomlEntry      { mime: string; label: string; action: EntryAction; }
interface TomlDesktop    { label: string; icon: string; action: EntryAction; }
export interface TomlPlugin { name: string; contextMenu: TomlEntry[]; toolbar: TomlEntry[]; desktop?: TomlDesktop[]; }
declare var noodleosPlugins: TomlPlugin[] | undefined;

/** The file an entry runs on; empty for a space entry or a desktop tool. */
export interface FileParams { filePath: string; fileName: string; mimeType: string }
const NO_FILE: FileParams = { filePath: '', fileName: '', mimeType: '' };

/** A menu entry, ready to run. Menus put a separator before the nodes. */
export interface PluginEntry { label: string; icon: string; isNode: boolean; run(): void }

/** A desktop tool. `key` identifies it in the workspace doc (its icon position). */
export interface DesktopTool { key: string; pluginName: string; label: string; icon: string; run(): void }

export function tomlPlugins(): TomlPlugin[] {
  return (typeof noodleosPlugins !== 'undefined' && noodleosPlugins) ? noodleosPlugins : [];
}

export function jsPlugins(): JsPluginDef[] {
  return window.noodleos?._jsPlugins ?? [];
}

/**
 * The menu entries for a file, or for an empty spot (file = null). An entry
 * with an empty mime belongs to empty spots only.
 */
export function menuEntries(file: FileParams | null): PluginEntry[] {
  const matches = (mime: string) => file ? mime !== '' && file.mimeType.startsWith(mime) : mime === '';
  const params  = file ?? NO_FILE;
  const out: PluginEntry[] = [];

  for (const plugin of tomlPlugins()) {
    for (const e of plugin.contextMenu) {
      if (matches(e.mime)) out.push({ label: e.label, icon: 'bx-link-external', isNode: false, run: () => runAction(plugin.name, e.action, params) });
    }
  }
  for (const plugin of jsPlugins()) {
    for (const e of plugin.contextMenu ?? []) {
      if (matches(e.mime)) out.push({ label: e.label ?? plugin.name, icon: 'bx-link-external', isNode: false, run: () => runJsEntry(plugin.name, e, params) });
    }
  }
  if (!file) {
    for (const plugin of jsPlugins()) {
      if (plugin.node) out.push({ label: plugin.name, icon: 'bx-network-chart', isNode: true, run: () => runNode(plugin.name) });
    }
  }
  return out;
}

/** Every desktop tool declared by a plugin. */
export function desktopTools(): DesktopTool[] {
  const out: DesktopTool[] = [];
  for (const plugin of tomlPlugins()) {
    for (const d of plugin.desktop ?? []) {
      out.push({ key: `${plugin.name}/${d.label}`, pluginName: plugin.name, label: d.label, icon: d.icon,
                 run: () => runAction(plugin.name, d.action, NO_FILE) });
    }
  }
  for (const plugin of jsPlugins()) {
    const d = plugin.desktop;
    if (!d) continue;
    const run = d.run ? () => { PluginLog.guard(plugin.name, () => d.run!(createPluginUI(plugin.name))); }
              : plugin.node ? () => runNode(plugin.name)
              : null;
    if (!run) continue;   // reported when it registered (PluginLog.checkDef)
    const label = d.label ?? plugin.name;
    out.push({ key: `${plugin.name}/${label}`, pluginName: plugin.name, label, icon: d.icon ?? 'bx-wrench', run });
  }
  return out;
}

/** Launch a desktop tool, or bring its open window to the front. */
export function launchTool(tool: DesktopTool): void {
  const open = Workspace.findPluginWindow(tool.pluginName);
  if (open) Workspace.focusWindow(open);
  else tool.run();
}

// ---------------------------------------------------------------------------

export function runAction(pluginName: string, action: EntryAction, params: FileParams): void {
  if (action.type === 'script') runScript(pluginName, action.value, params);
  else openUrl(action.value, params);
}

/** A {share_url} needs a public link to the file: reuse one, or ask to create it. */
function openUrl(template: string, params: FileParams): void {
  if (template.includes('{share_url}') && params.filePath) openWithShare(template, params);
  else window.open(substituteUrl(template, params, ''), '_blank');
}

async function openWithShare(template: string, params: FileParams): Promise<void> {
  const enc = encodeURIComponent(params.filePath);
  const lookupRes = await Client.noodleosFetch(`/share/for-file?file=${enc}`);
  let hash: string;
  if (lookupRes.ok) {
    hash = await lookupRes.text();
  } else {
    if (!confirm(`"${params.fileName}" is not shared. Create a public share link to open it in this app?`)) return;
    const createRes = await Client.noodleosFetch(`/share/auto?file=${enc}`, { method: 'POST' });
    if (!createRes.ok) { alert('Failed to create share link.'); return; }
    hash = await createRes.text();
  }
  const shareUrl = `${window.location.origin}/s/${hash}/file?file=${enc}`;
  window.open(substituteUrl(template, params, shareUrl), '_blank');
}

function runJsEntry(pluginName: string, e: JsPluginEntry, params: FileParams): void {
  const script = e.script;
  if (typeof script === 'function') PluginLog.guard(pluginName, () => script(params, createPluginUI(pluginName)));
  else if (typeof e.script === 'string') runScript(pluginName, e.script, params);
  else if (e.url) openUrl(e.url, params);
}

function runNode(pluginName: string): void {
  const def = NodeGraph.getDef(pluginName);
  if (!def) return;
  const { inputs, output } = NodeGraph.preparePorts(pluginName, def);
  PluginLog.guard(pluginName, () => def.run(inputs, output, createPluginUI(pluginName)));
}

/** A TOML script defines `run(params, ui)`. */
export function runScript(pluginName: string, script: string, params: FileParams): void {
  PluginLog.guard(pluginName, () => {
    const run = new Function(script + '\nreturn run;')();
    if (typeof run !== 'function') throw new Error('the script must define a function named "run"');
    return run(params, createPluginUI(pluginName));
  });
}

export function substituteUrl(template: string, params: FileParams, shareUrl: string): string {
  const downloadUrl = `${window.location.origin}/download?file=${encodeURIComponent(params.filePath)}`;
  return template
    .replace(/\{download_url\}/g, encodeURIComponent(downloadUrl))
    .replace(/\{file_path\}/g, encodeURIComponent(params.filePath))
    .replace(/\{file_name\}/g, encodeURIComponent(params.fileName))
    .replace(/\{mime_type\}/g, encodeURIComponent(params.mimeType))
    .replace(/\{share_url\}/g, encodeURIComponent(shareUrl));
}
