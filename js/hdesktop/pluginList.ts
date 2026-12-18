/*
 * Settings → Plugins. Plugins only exist once the browser has run their
 * code, so what each one adds is drawn here, from the registry
 * (window.noodleos._jsPlugins) and the plugin log; the rest of the tab comes
 * from the server. The search at the top of the tab is here too.
 */

import * as PluginLog from '../pluginLog.js';
import { esc } from '../widget.js';
import * as Workspace from './workspace.js';
import { chooseOpener, chosenOpener, openersOf } from './pluginUI.js';

/** The kind an editor of plugin code opens (KIND in pluginScripts.ts, which draws on this module). */
const SCRIPT = 'plugin-script';

/** Which editor "Edit" opens a plugin's code in: a choice among those there are. */
function renderEditorChoice(): void {
  const box = document.getElementById('plugin-editor-choice');
  if (!box) return;
  const chosen = chosenOpener(SCRIPT)?.plugin;
  box.innerHTML = `<label>Edit plugins with <select class="form-control">${openersOf(SCRIPT).map(o =>
    `<option value="${esc(o.plugin)}"${o.plugin === chosen ? ' selected' : ''}>${esc(o.label)}</option>`).join('')}</select></label>`;
  box.querySelector('select')!.onchange = e => chooseOpener(SCRIPT, (e.target as HTMLSelectElement).value);
}

/** The window badge (titlebar) for how this plugin's windows sync. */
function syncBadge(pluginName: string): string {
  const b = Workspace.syncLevelBadge(Workspace.pluginSync(pluginName));
  return `<span class="noodleos-window-badge plugin-sync" data-tone="${b.tone ?? 'normal'}" title="${esc(b.label)}" aria-label="${esc(b.label)}"><i class="bx ${b.icon}"></i></span>`;
}

const CONTAINER = 'settings-js-plugins';
/** Plugins added in Settings load as "added/<name>" (addedJsKey in NoodleOS/Plugin.hs). */
const ADDED_PREFIX = 'added/';

/**
 * The server draws a card for each JavaScript plugin added in Settings; what
 * its code registers is only known here, so fill in its description, chips,
 * badge and errors.
 */
function fillAddedCards(plugins: JsPluginDef[], problems: readonly PluginLog.PluginProblem[]): void {
  for (const cardEl of document.querySelectorAll<HTMLElement>('[data-js-file]')) {
    const key = cardEl.dataset.jsFile!;
    const defs = plugins.filter(p => p._file === key);
    const loadError = problems.find(p => p.phase === 'load' && p.file === key);
    const rejected = problems.filter(p => p.phase === 'register' && p.file === key);
    const desc = cardEl.querySelector('.plugin-js-desc');
    if (desc) desc.textContent = defs.map(d => d.description).filter(Boolean).join(' ');
    const chipsEl = cardEl.querySelector('.plugin-chips');
    if (chipsEl) {
      const chips = defs.map(d => chipsOf(d)).join('');
      const errors = [loadError && `didn't load: ${loadError.message}`, ...rejected.map(p => `not registered: ${p.message}`)]
        .filter(Boolean).map(m => `<span class="plugin-chip plugin-chip-error"><i class="bx bx-error-circle"></i>${esc(m as string)}</span>`).join('');
      chipsEl.innerHTML = errors + (chips || (errors ? '' : '<span class="plugin-chip plugin-chip-empty">registers nothing</span>'));
    }
    const slot = cardEl.querySelector('.plugin-sync-slot');
    if (slot) slot.innerHTML = defs[0] ? syncBadge(defs[0].name) : '';
    cardEl.classList.toggle('plugin-item-broken', !!loadError || rejected.length > 0);
  }
}

/** Draw the list into the Settings window, if it's open. */
export function render(): void {
  const box = document.getElementById(CONTAINER);
  if (!box) return;
  const files = (box.dataset.files ?? '').split('\n').filter(Boolean);
  const plugins = window.noodleos?._jsPlugins ?? [];
  const problems = PluginLog.getProblems();

  renderEditorChoice();
  fillAddedCards(plugins, problems);
  if (files.length === 0 && plugins.every(p => p._file?.startsWith(ADDED_PREFIX))) {
    box.innerHTML = document.querySelector('[data-js-file]') ? ''
      : '<p class="settings-hint">None yet. Add one above, or name files with <code>plugin_js</code> in the config.</p>';
    search();
    return;
  }
  // Every configured file, then any plugin registered from elsewhere (e.g. the console).
  // Plugins added in Settings have their own cards (fillAddedCards).
  const byFile = new Map<string, JsPluginDef[]>(files.map(f => [f, []]));
  for (const p of plugins) {
    const f = p._file ?? '';
    if (f.startsWith(ADDED_PREFIX)) continue;
    if (!byFile.has(f)) byFile.set(f, []);
    byFile.get(f)!.push(p);
  }
  box.innerHTML = [...byFile].map(([file, defs]) => fileBlock(file, defs, problems)).join('');
  search();
}

/**
 * Show only the plugins the search box matches: every word, anywhere in the
 * card (name, description, what it adds, where it's from). Code being edited
 * in a card isn't searched.
 */
function search(): void {
  const box = document.querySelector<HTMLInputElement>('#plugin-search');
  const panel = box?.closest('.settings-tab-panel');
  if (!box || !panel) return;
  const words = box.value.toLowerCase().split(/\s+/).filter(Boolean);
  const cards = [...panel.querySelectorAll<HTMLElement>('.plugin-item')];
  for (const card of cards) {
    const text = [...card.children].filter(el => !el.classList.contains('plugin-item-body')).map(el => el.textContent).join(' ').toLowerCase();
    card.hidden = !words.every(w => text.includes(w));
  }
  // A file or a group with nothing left to show goes too.
  for (const block of panel.querySelectorAll<HTMLElement>('.plugin-file-block, .plugin-group')) {
    block.hidden = words.length > 0 && !block.querySelector('.plugin-item:not([hidden])');
  }
  const none = document.getElementById('plugin-search-none');
  if (none) none.hidden = words.length === 0 || cards.some(card => !card.hidden);
}

document.addEventListener('input', e => { if ((e.target as Element).id === 'plugin-search') search(); });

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

/** What a plugin adds, as chips. */
function chipsOf(d: JsPluginDef): string {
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
  for (const o of d.opens ?? []) chip('bx-window-open', `Opens ${o.kind}`, 'what asks for this kind to be opened can be given to it');
  return chips.join('');
}

function card(d: JsPluginDef, file: string): string {
  const chips = chipsOf(d) || '<span class="plugin-chip plugin-chip-empty">adds nothing yet</span>';
  return `<div class="plugin-item plugin-item-static">
    <div class="plugin-item-header"><span class="plugin-item-toggle"><i class="bx bx-code-alt"></i></span>
    <span class="plugin-item-name">${esc(d.name)}</span>${syncBadge(d.name)}<span class="plugin-source" data-source="js" title="Loaded from ${esc(file)}">${esc(file || 'runtime')}</span></div>
    ${typeof d.description === 'string' && d.description ? `<p class="plugin-desc">${esc(d.description)}</p>` : ''}
    <div class="plugin-chips">${chips}</div></div>`;
}
