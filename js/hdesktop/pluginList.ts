/*
 * The JavaScript section of Settings → Plugins. JS plugins only exist once
 * the browser has run their files, so this part of the list is drawn here,
 * from the registry (window.filehub._jsPlugins) and the plugin log; the rest
 * of the tab comes from the server. Cards look like the server's
 * (pluginChips in Filehub/Template/Settings.hs).
 */

import * as PluginLog from '../pluginLog.js';
import { esc } from '../widget.js';
import * as Workspace from './workspace.js';

/** The window badge (titlebar) for how this plugin's windows sync. */
function syncBadge(pluginName: string): string {
  const b = Workspace.syncLevelBadge(Workspace.pluginSync(pluginName));
  return `<span class="filehub-window-badge plugin-sync" data-tone="${b.tone ?? 'normal'}" title="${esc(b.label)}" aria-label="${esc(b.label)}"><i class="bx ${b.icon}"></i></span>`;
}

const CONTAINER = 'settings-js-plugins';

/** Draw the list into the Settings window, if it's open. */
export function render(): void {
  const box = document.getElementById(CONTAINER);
  if (!box) return;
  const files = (box.dataset.files ?? '').split('\n').filter(Boolean);
  const plugins = window.filehub?._jsPlugins ?? [];
  const problems = PluginLog.getProblems();

  if (files.length === 0 && plugins.length === 0) {
    box.innerHTML = '<p class="settings-hint">None. Add files with <code>plugin_js</code> in the config, or <code>--plugin-js</code>.</p>';
    return;
  }
  // Every configured file, then any plugin registered from elsewhere (e.g. the console).
  const byFile = new Map<string, JsPluginDef[]>(files.map(f => [f, []]));
  for (const p of plugins) {
    const f = p._file ?? '';
    if (!byFile.has(f)) byFile.set(f, []);
    byFile.get(f)!.push(p);
  }
  box.innerHTML = [...byFile].map(([file, defs]) => fileBlock(file, defs, problems)).join('');
}

function fileBlock(file: string, defs: JsPluginDef[], problems: readonly PluginLog.PluginProblem[]): string {
  const loadError = problems.find(p => p.phase === 'load' && p.file === file);
  const rejected = problems.filter(p => p.phase === 'register' && p.file === file);
  const status = loadError
    ? `<span class="plugin-status plugin-status-error" title="${esc(loadError.message)}"><i class="bx bx-error-circle"></i> didn't load</span>`
    : `<span class="plugin-status"><i class="bx bx-check-circle"></i> ${defs.length} plugin${defs.length === 1 ? '' : 's'}</span>`;
  const head = `<div class="plugin-file"><i class="bx bx-file-blank"></i><span>${esc(file || 'registered at runtime')}</span>${status}</div>`;
  const error = loadError ? `<div class="plugin-error">${esc(loadError.message)}</div>` : '';
  const cards = defs.map(d => card(d, file)).join('');
  const bad = rejected.map(p => `<div class="plugin-item plugin-item-static plugin-item-broken">
      <div class="plugin-item-header"><span class="plugin-item-toggle"><i class="bx bx-error-circle"></i></span>
      <span class="plugin-item-name">${esc(p.plugin ?? '(unnamed)')}</span><span class="plugin-source" data-source="js">${esc(file)}</span></div>
      <div class="plugin-error">Not registered: ${esc(p.message)}</div></div>`).join('');
  return `<div class="plugin-file-block">${head}${error}${cards}${bad}</div>`;
}

function card(d: JsPluginDef, file: string): string {
  const chips: string[] = [];
  const chip = (icon: string, label: string, tip: string) =>
    chips.push(`<span class="plugin-chip" title="${esc(tip)}"><i class="bx ${icon}"></i>${esc(label)}</span>`);
  if (d.node) {
    const ins = (d.node.inputs ?? []).map(i => i.name + (i.types?.length ? ` (${i.types.join(' | ')})` : i.accepts?.length ? ` (${i.accepts.join(' | ')})` : '')).join(', ');
    const out = d.node.output ? (d.node.output.type ?? d.node.output.produces ?? 'any') : '';
    chip('bx-network-chart', `Node: ${ins || 'no inputs'}${out ? ` → ${out}` : ''}`, 'a window you connect to other nodes with cables');
  }
  if (d.desktop) chip('bx-grid-alt', `Desktop: ${d.desktop.label ?? d.name}`, 'an icon on the Home desktop');
  for (const e of d.contextMenu ?? []) chip('bx-menu', `Menu: ${e.label ?? d.name}`, e.mime ? `on ${e.mime} files` : 'on an empty spot');
  for (const e of d.toolbar ?? []) chip('bx-dock-top', `Toolbar: ${e.label ?? d.name}`, `for ${e.mime} files`);
  for (const e of d.viewer ?? []) chip('bx-show', `Opens ${e.mime}`, 'replaces the viewer for these files');
  if (chips.length === 0) chips.push('<span class="plugin-chip plugin-chip-empty">adds nothing yet</span>');
  return `<div class="plugin-item plugin-item-static">
    <div class="plugin-item-header"><span class="plugin-item-toggle"><i class="bx bx-code-alt"></i></span>
    <span class="plugin-item-name">${esc(d.name)}</span>${syncBadge(d.name)}<span class="plugin-source" data-source="js" title="Loaded from ${esc(file)}">${esc(file || 'runtime')}</span></div>
    ${typeof d.description === 'string' && d.description ? `<p class="plugin-desc">${esc(d.description)}</p>` : ''}
    <div class="plugin-chips">${chips.join('')}</div></div>`;
}
