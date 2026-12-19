/*
 * Settings → Plugins. A plugin is a row that opens: its name and what it is,
 * then, opened, what it adds and where it's from. Plugins only exist once the
 * browser has run their code, so those from files are drawn here, from the
 * registry (window.noodleos._jsPlugins) and the plugin log, and the rows the
 * server draws for those added in Settings are filled in. The search, and
 * opening a row, are here too.
 */

import { tr } from '../i18n.js';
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
  const editors = openersOf(SCRIPT);
  // With one editor there's nothing to choose.
  if (editors.length < 2) { box.replaceChildren(); return; }
  const chosen = chosenOpener(SCRIPT)?.plugin;
  box.innerHTML = `<label>Edit plugins with <select class="form-control">${editors.map(o =>
    `<option value="${esc(o.plugin)}"${o.plugin === chosen ? ' selected' : ''}>${esc(o.label)}</option>`).join('')}</select></label>`;
  box.querySelector('select')!.onchange = e => chooseOpener(SCRIPT, (e.target as HTMLSelectElement).value);
}

/** The window badge (titlebar) for how this plugin's windows sync. */
function syncBadge(pluginName: string): string {
  const b = Workspace.syncLevelBadge(Workspace.pluginSync(pluginName));
  return `<span class="noodleos-window-badge plugin-sync" data-tone="${b.tone ?? 'normal'}" title="${esc(b.label)}" aria-label="${esc(b.label)}"><i class="bx ${b.icon}"></i></span>`;
}

/** Plugins added in Settings load as "added/<name>" (addedJsKey in NoodleOS/Plugin.hs). */
const ADDED_PREFIX = 'added/';

/** One thing a plugin adds. */
interface Adds { icon: string; label: string; tip: string }

function addsOf(d: JsPluginDef): Adds[] {
  const adds: Adds[] = [];
  const add = (icon: string, label: string, tip: string) => adds.push({ icon, label, tip });
  if (d.node) {
    const ins = (d.node.inputs ?? []).map(i => i.name + (i.types?.length ? ` (${i.types.join(' | ')})` : i.accepts?.length ? ` (${i.accepts.join(' | ')})` : '')).join(', ');
    const out = d.node.output ? (d.node.output.type ?? d.node.output.produces ?? 'any') : '';
    add('bx-network-chart', tr('Node: {inputs}', { inputs: (ins || tr('no inputs')) + (out ? ` → ${out}` : '') }), tr('a window you connect to other nodes with cables'));
  }
  if (d.desktop) add('bx-grid-alt', tr('Desktop: {name}', { name: d.desktop.label ?? d.name }), tr('an icon on the Home desktop'));
  for (const e of d.contextMenu ?? []) add('bx-menu', tr('Menu: {name}', { name: e.label ?? d.name }), e.mime ? tr('on {type} files', { type: e.mime }) : tr('on an empty spot'));
  for (const e of d.toolbar ?? []) add('bx-dock-top', tr('Toolbar: {name}', { name: e.label ?? d.name }), tr('for {type} files', { type: e.mime }));
  for (const e of d.viewer ?? []) add('bx-show', tr('Opens {what}', { what: e.mime }), tr('replaces the viewer for these files'));
  for (const o of d.opens ?? []) add('bx-window-open', tr('Opens {what}', { what: o.kind }), tr('what asks for this kind to be opened can be given to it'));
  return adds;
}

/** What a row says of its plugins without being opened: what they are, else what they add. */
function summaryOf(defs: JsPluginDef[]): string {
  const said = defs.map(d => d.description).filter(Boolean).join(' ');
  return said || defs.flatMap(addsOf).map(a => a.label).join(' · ');
}

const chip = (cls: string, icon: string, label: string, tip = '') =>
  `<span class="plugin-chip ${cls}" title="${esc(tip)}"><i class="bx ${icon}"></i>${esc(label)}</span>`;

/** The chips of an opened row: what went wrong first, then what the plugins add. */
function chipsOf(defs: JsPluginDef[], errors: string[]): string {
  const adds = defs.flatMap(addsOf).map(a => chip('', a.icon, a.label, a.tip)).join('');
  const wrong = errors.map(m => chip('plugin-chip-error', 'bx-error-circle', m)).join('');
  return wrong + (adds || (wrong ? '' : `<span class="plugin-chip plugin-chip-empty">${tr('adds nothing yet')}</span>`));
}

/** Why a file's code isn't (all) running, from the plugin log. */
function errorsOf(file: string, problems: readonly PluginLog.PluginProblem[]): string[] {
  return problems.filter(p => p.file === file && (p.phase === 'load' || p.phase === 'register'))
    .map(p => p.phase === 'load' ? tr("didn't load: {why}", { why: p.message }) : tr('not registered: {why}', { why: p.message }));
}

/**
 * The server draws a row for each JavaScript plugin added in Settings; what
 * its code registers is only known here, so fill in what it is, what it adds,
 * its badge and errors.
 */
function fillAddedRows(plugins: JsPluginDef[], problems: readonly PluginLog.PluginProblem[]): void {
  for (const row of document.querySelectorAll<HTMLElement>('[data-js-file]')) {
    const file = row.dataset.jsFile!;
    const defs = plugins.filter(p => p._file === file);
    const errors = errorsOf(file, problems);
    const set = (sel: string, html: string) => { const el = row.querySelector(sel); if (el) el.innerHTML = html; };
    set('.plugin-item-summary', esc(errors[0] ?? summaryOf(defs)));
    set('.plugin-desc', esc(defs.map(d => d.description).filter(Boolean).join(' ')));
    set('.plugin-chips', chipsOf(defs, errors));
    set('.plugin-sync-slot', defs[0] ? syncBadge(defs[0].name) : '');
    row.classList.toggle('plugin-item-broken', errors.length > 0);
  }
}

/** A row for a plugin a file registered: the same as the server's rows (pluginRow in Template/Settings.hs). */
function row(name: string, summary: string, shown: string, body: string, broken = false): string {
  return `<div class="plugin-item${broken ? ' plugin-item-broken' : ''}">
    <div class="plugin-item-header"><span class="plugin-item-toggle"><i class="bx bx-chevron-right"></i></span>
      <span class="plugin-item-name">${esc(name)}</span><span class="plugin-item-summary">${esc(summary)}</span>${shown}</div>
    <div class="plugin-item-body">${body}</div></div>`;
}

/** Opens a file's code, to read (pluginScripts.ts), if this page has it. */
function viewCode(file: string, label = ''): string {
  if (window.noodleos?._sources[file] === undefined) return '';
  return `<button class="btn ${label ? 'btn-sm' : 'btn-icon btn-xs'}" title="${tr('Read its code')}" aria-label="${tr('Read its code')}" data-view-file="${esc(file)}"><i class="bx bx-code-alt"></i>${label && ' ' + label}</button>`;
}

const fromFile = (file: string) =>
  `<p class="plugin-from">${file ? tr('From {file}', { file: `<code>${esc(file)}</code>` }) : tr('Registered while the page ran, not from a file')}</p>`;

/** Everything about one plugin: what it is, what it adds, where it's from. An opened row's body, and the Details window's. */
export function details(d: JsPluginDef): string {
  return (d.description ? `<p class="plugin-desc">${esc(d.description)}</p>` : '')
    + `<div class="plugin-chips">${chipsOf([d], [])}</div>` + fromFile(d._file ?? '');
}

/** The rows of one file: its plugins, and what of it didn't load or register. */
function fileRows(file: string, defs: JsPluginDef[], problems: readonly PluginLog.PluginProblem[]): string {
  const errors = errorsOf(file, problems);
  const rows = defs.map(d => row(d.name, summaryOf([d]), viewCode(file) + syncBadge(d.name), details(d)));
  // What went wrong belongs to the file, not to one of its plugins.
  if (errors.length > 0) rows.push(row(file, errors[0], viewCode(file), `<div class="plugin-chips">${chipsOf([], errors)}</div>` + fromFile(file), true));
  return rows.join('');
}

/**
 * A window saying what a plugin is: what Home's icons offer as "Details".
 * `open` makes the window (a plugin window like any other: pluginUI.ts).
 */
export function showDetails(pluginName: string, open: (title: string) => { body: HTMLElement; show(): void }): void {
  const def = (window.noodleos?._jsPlugins ?? []).find(p => p.name === pluginName);
  if (!def) return;
  const win = open(`About ${def.name}`);
  win.body.classList.add('plugin-details');
  win.body.innerHTML = `<h3>${esc(def.name)} ${syncBadge(def.name)}</h3>${details(def)}${viewCode(def._file ?? '', tr('Read its code'))}`;
  win.show();
}

/** Draw the list into the Settings window, if it's open. */
export function render(): void {
  const boxes = [...document.querySelectorAll<HTMLElement>('[data-plugin-files]')];
  if (boxes.length === 0) return;
  const plugins = window.noodleos?._jsPlugins ?? [];
  const problems = PluginLog.getProblems();
  const filesOf = (box: HTMLElement) => (box.dataset.pluginFiles ?? '').split('\n').filter(Boolean);
  const listed = new Set(boxes.flatMap(filesOf));

  renderEditorChoice();
  fillAddedRows(plugins, problems);
  for (const box of boxes) {
    // Drawn again whenever plugins change: the rows that were open stay open.
    const open = new Set([...box.querySelectorAll('.plugin-item.expanded .plugin-item-name')].map(el => el.textContent));
    const files = filesOf(box);
    // Plugins from no file any group lists (registered from the console, say) go with the config's.
    if (box.dataset.takesUnfiled !== undefined) {
      files.push(...new Set(plugins.map(p => p._file ?? '').filter(f => !listed.has(f) && !f.startsWith(ADDED_PREFIX))));
    }
    box.innerHTML = files.map(f => fileRows(f, plugins.filter(p => (p._file ?? '') === f), problems)).join('');
    for (const name of box.querySelectorAll('.plugin-item-name')) {
      if (open.has(name.textContent)) name.closest('.plugin-item')!.classList.add('expanded');
    }
  }
  search();
}

/**
 * Show only the plugins the search box matches: every word, anywhere in the
 * row (name, description, what it adds, where it's from).
 */
function search(): void {
  const box = document.querySelector<HTMLInputElement>('#plugin-search');
  const panel = box?.closest('.settings-tab-panel');
  if (!box || !panel) return;
  const words = box.value.toLowerCase().split(/\s+/).filter(Boolean);
  const cards = [...panel.querySelectorAll<HTMLElement>('.plugin-item')];
  for (const card of cards) {
    const text = (card.textContent ?? '').toLowerCase();
    card.hidden = !words.every(w => text.includes(w));
  }
  // A group with nothing to show goes too: none matching, or (those from files) none at all.
  for (const group of panel.querySelectorAll<HTMLElement>('.plugin-group')) {
    const any = group.querySelector('.plugin-item:not([hidden])');
    group.hidden = !any && (words.length > 0 || !group.querySelector('#settings-js-added'));
  }
  const none = document.getElementById('plugin-search-none');
  if (none) none.hidden = words.length === 0 || cards.some(card => !card.hidden);
}

document.addEventListener('input', e => { if ((e.target as Element).id === 'plugin-search') search(); });

// A row opens and closes when its header is clicked (not one of its buttons).
document.addEventListener('click', e => {
  const target = e.target as Element;
  if (target.closest('button')) return;
  target.closest('.plugin-item-header')?.closest('.plugin-item')?.classList.toggle('expanded');
});
