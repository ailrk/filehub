'use strict';

declare var htmx: any;

declare global {
  interface HTMLVideoElement { _hoverInited?: boolean; }
}

import * as Balloon from './widget.js';
import * as Cookie from './cookie.js';
import * as DesktopContextmenu from './hdesktop/contextmenu.js';
import * as DesktopDrag from './hdesktop/drag.js';
import * as DesktopScroll from './hdesktop/scroll.js';
import * as DesktopSelected from './hdesktop/selected.js';
import * as DesktopSort from './hdesktop/sort.js';
import * as Thumbnails from './hdesktop/thumbnails.js';
import * as MobileCloseSidebar from './hmobile/closeSidebar.js';
import * as MobilePanel from './hmobile/panel.js';
import * as MobileSelected from './hmobile/selected.js';
import { registerModal, makeModal, appendModal, esc, makeTabs } from './widget.js';
import { showNewFileModal, showNewFolderModal } from './hshared-modal.js';
import * as Home from './hdesktop/home.js';
import * as Editor from './hdesktop/editor.js';
import * as NodeGraph from './hdesktop/nodeGraph.js';
import * as Workspace from './hdesktop/workspace.js';
import * as WorkspaceStore from './workspace/browser.js';
import * as Doc from './workspace/doc.js';
import type { Live, WindowFields } from './workspace/doc.js';
import Viewer, { setWindowProvider, ViewerSaveState } from './viewer.js';
import type { DeleteProgressed, MoveProgressed, PasteProgressed, TaskCompleted, TaskFailed, UploadProgressed } from './def.js';
import { Display } from './def.js';
import { createPluginUI } from './hdesktop/pluginUI.js';
import { i18n } from './i18n.js';
import * as Client from './client.js';
import * as Debug from './debug.js';
import * as PluginLog from './pluginLog.js';
import * as Wallpaper from './wallpaper.js';
import * as Presence from './hdesktop/presence.js';
import * as PluginList from './hdesktop/pluginList.js';

const balloonWaitTime = 2000;
let display: Display = Cookie.getCookie('display')! as Display;
// Cookie can be stale when switching between desktop/mobile emulation in DevTools.
// Fall back to DOM: control-panel-btn only exists in the mobile template.
if (display === 'Desktop' && document.getElementById('control-panel-btn')) {
  display = 'Mobile';
}
let evtSource: EventSource | null;
let workspaceStore: WorkspaceStore.WorkspaceStore | null = null;
const taskLabels: Map<number, string> = new Map();

document.addEventListener('DOMContentLoaded', () => {
  PluginLog.install();  // first: report plugins that failed to load
  PluginLog.onProblem(() => PluginList.render());
  document.body.addEventListener('htmx:afterSettle', () => PluginList.render());
  registerModal();
  Client.init();
  document.body.addEventListener('filehub:sessionExpired', onSessionExpired);

  document.addEventListener('click', onActionClick);

  if (display === 'Desktop') {
    Wallpaper.init();
    DesktopContextmenu.register();
    DesktopSelected.register();
    DesktopDrag.register();
    DesktopScroll.register();
    DesktopSort.register();
    document.addEventListener('click', closeDropdowns);
    document.addEventListener('htmx:afterSettle', closeDropdowns);
    document.addEventListener('click', openPluginScriptOnClick);
    NodeGraph.init();
    patchRegisterPlugin();  // node plugin defs first, so their windows can be reopened
    setWindowProvider((title, winOpts) => {
      const h = Workspace.openWindow(Doc.VIEWER_PLUGIN, {
        title, width: winOpts?.width ?? 680, height: winOpts?.height ?? 460,
        id: winOpts?.id, x: winOpts?.x, y: winOpts?.y,
      });
      // The viewer's synced state is its location: saved when it navigates here,
      // followed (by this window's own viewer) when another tab or device does.
      const viewerLocation = Workspace.windowState<ViewerSaveState | null>(h.id, Doc.VIEWER_LOCATION_KEY, null);
      return {
        body: h.body,
        root: h.root,
        show() { h.show(); },
        close() { h.close(); },
        addCloseListener(cb) {
          const prev = h.onClose;
          h.onClose = () => { prev?.(); cb(); };
        },
        updateState(s: ViewerSaveState) { viewerLocation.set(s); },
        onRemoteState(cb) { viewerLocation.subscribe(loc => { if (isCompleteLocation(loc)) cb(loc); }); },
      };
    });
    workspaceStore = WorkspaceStore.start(i18n().workspaceDoc);
    Workspace.init(workspaceStore, windowKinds);
    workspaceStore.pull();
    document.addEventListener('visibilitychange', () => {
      if (document.visibilityState === 'visible') workspaceStore?.pull();
    });
    const homeCanvas = document.getElementById('home-canvas');
    if (homeCanvas) Home.mount(homeCanvas);
    Workspace.addHomeListener(Home.renderSidebarSummary);
  }

  if (display === 'Mobile') {
    MobileCloseSidebar.register();
    MobileSelected.register();
    MobilePanel.register();
    DesktopSort.register();
    document.querySelector('#table')?.addEventListener('contextmenu', e => e.preventDefault());
  }

  document.addEventListener('filehub:themeChanged', handleThemeChanged);
  document.addEventListener('click', openViewerOnClick);
  document.addEventListener('click', e => openEditorOnClick(e, display));
  document.addEventListener('click', openBlankOnClick);
  document.body.addEventListener('htmx:responseError', handleError);

  document.body.addEventListener('htmx:beforeRequest', (e: any) => {
    const targetIsIndex = (e.detail.target as HTMLElement)?.id === 'index';
    const triggerWantsSpinner = (e.detail.elt as HTMLElement)?.getAttribute('hx-indicator') === '#global-spinner';
    if (!targetIsIndex && !triggerWantsSpinner) return;
    document.getElementById('view')?.classList.add('view-loading');
    document.getElementById('global-spinner')?.classList.add('htmx-request');
  });

  const clearViewLoading = () => {
    document.getElementById('view')?.classList.remove('view-loading');
    document.getElementById('global-spinner')?.classList.remove('htmx-request');
  };

  document.body.addEventListener('htmx:afterSwap',    clearViewLoading);
  document.body.addEventListener('htmx:responseError', clearViewLoading);

  document.body.addEventListener('htmx:afterSettle', () => {
    if (display === 'Desktop') {
      DesktopScroll.rebind();
      DesktopSelected.collectFromHtml();
      updatePluginToolbarActions();
      patchRegisterPlugin();
      Workspace.rerender();
      const homeCanvas = document.getElementById('home-canvas');
      if (homeCanvas && !Home.isMounted()) {
        Home.mount(homeCanvas);
      } else if (!homeCanvas && Home.isMounted()) {
        Home.unmount();
      }
      Home.renderSidebarSummary();
    }
    initTomlEditors();
    initPluginToggles();
    showCurrentFolder();
    if (display === 'Desktop') { initVideoHover(); Thumbnails.scan(); }
  });


  document.addEventListener('animationend', (e: AnimationEvent) => {
    const el = e.target as Element;
    if ((e as any).animationName === 'pastedFlash') {
      el.classList.remove('pasted-new');
    }
  });

  initTomlEditors();
  initPluginToggles();
  showCurrentFolder();
  if (display === 'Desktop') { initVideoHover(); Thumbnails.scan(); }
});


/** A long path scrolls sideways: keep its end, the current folder, in view. */
function showCurrentFolder(): void {
  const crumb = document.getElementById('path-breadcrumb');
  if (crumb) crumb.scrollLeft = crumb.scrollWidth;
}


if ('serviceWorker' in navigator && window.top === window.self) {
  window.addEventListener('load', () => {
    navigator.serviceWorker.register('/static/serviceWorker.js', { type: 'module' })
      .then(reg => console.log('Service worker registered:', reg))
      .catch(err => console.error('Service worker registration failed:', err));
  });
}


window.addEventListener('beforeunload', async () => {
  if (Client.isSessionExpired()) return;
  await Client.filehubFetch('/init', {
    method: 'POST',
    headers: { 'Content-Type': 'application/x-www-form-urlencoded' },
    body: new URLSearchParams({ res: window.innerWidth + 'x' + window.innerHeight }),
  });
});


startListenSSE();


function handleThemeChanged() {
  const oldLink = document.querySelector('link[rel="stylesheet"][href*="/theme.css"]') as HTMLLinkElement | null;
  if (!oldLink) return;
  const newLink = oldLink.cloneNode() as HTMLLinkElement;
  newLink.href = '/theme.css?v=' + Date.now();
  newLink.onload = () => oldLink.remove();
  oldLink.parentNode!.insertBefore(newLink, oldLink.nextSibling);
}


function onActionClick(e: MouseEvent): void {
  const btn = (e.target as Element).closest<HTMLElement>('[data-action]');
  if (!btn) return;
  switch (btn.dataset.action) {
    case 'new-folder':     showNewFolderModal();    break;
    case 'new-file':       showNewFileModal();      break;
    case 'toggle-theme':   handleToggleTheme(btn); break;
    case 'toggle-sidebar': handleToggleSidebar();  break;
    case 'debug-window':    openDebugWindow();        break;
    case 'settings-window': openSettingsWindow();     break;
  }
}


async function handleToggleTheme(btn: HTMLElement): Promise<void> {
  const current = btn.dataset.currentTheme;
  const next = current === 'light' ? 'dark' : 'light';
  btn.dataset.currentTheme = next;
  const icon = btn.querySelector('i');
  if (icon) icon.className = next === 'dark' ? 'bx bxs-sun' : 'bx bxs-moon';
  const t = i18n();
  btn.dataset.tooltip = next === 'dark' ? t.control_panel_light : t.control_panel_dark;
  await Client.filehubFetch('/theme/toggle');
  document.dispatchEvent(new Event('filehub:themeChanged'));
}


function handleToggleSidebar(): void {
  document.getElementById('index')?.classList.toggle('sidebar-collapsed');
  Client.filehubFetch('/sidebar/toggle');
}


function handleError(e: any) {
  const xhr = e.detail.xhr;
  const status = xhr.status;
  if (status === 401) return;  // handled by onSessionExpired
  let message = xhr.responseText as string;
  if (!message) {
    const statusMessages: Record<number, string> = {
      400: 'Bad Request', 401: 'Unauthorized', 402: 'Payment required',
      403: 'Forbidden resource', 404: 'Resource not found', 500: 'Server internal error',
    };
    message = statusMessages[status] ?? 'Something went wrong';
  }
  Balloon.pushBalloon({ kind: 'ErrorMsg', msg: `${message} ${status}`, duration: balloonWaitTime });
}


function openViewerOnClick(e: MouseEvent) {
  const el = (e.target as Element).closest<HTMLElement>('[data-action="open-viewer"]');
  if (!el) return;
  const path = (el.closest<HTMLElement>('[data-path]') ?? el).dataset.path ?? '';
  if (!path) return;
  const row = el.closest<HTMLElement>('[data-path]') ?? el;
  const targetId = Client.getCurrentTargetId();
  if (targetId) new Viewer({ path, mime: row.dataset.mime ?? '', targetId }).show();
}


/** A text file: the editor window on desktop, the editor modal on mobile. */
function openEditorOnClick(e: MouseEvent, display: string) {
  const row = (e.target as Element).closest<HTMLElement>('[data-action="open-editor"]')?.closest<HTMLElement>('[data-path]');
  const path = row?.dataset.path;
  const targetId = Client.getCurrentTargetId();
  if (!path || !targetId) return;
  if (display === 'Desktop') {
    Editor.open({ targetId, path, name: row.dataset.name ?? decodeURIComponent(path).split('/').pop()! });
  } else {
    htmx.ajax('GET', `/modal/editor?file=${encodeURIComponent(path)}`, { target: '#index', swap: 'beforeend' });
  }
}


function openPluginScriptOnClick(e: MouseEvent) {
  const el = (e.target as Element).closest<HTMLElement>('[data-action="plugin-script"]');
  if (!el) return;
  const script = el.dataset.pluginScript ?? '';
  if (!script) return;
  const row = el.closest<HTMLElement>('[data-path]');
  const filePath = row?.dataset.path ?? '';
  const fileName = row?.dataset.name ?? '';
  const fileMime = row?.dataset.mime ?? '';
  runPluginScript(script, filePath, fileName, fileMime, '');
}


function openBlankOnClick(e: MouseEvent) {
  const el = (e.target as Element).closest<HTMLElement>('[data-action="open-blank"]');
  if (!el) return;
  const path = (el.closest<HTMLElement>('[data-path]') ?? el).dataset.path ?? '';
  if (path) {
    const targetId = Client.getCurrentTargetId();
    const targetParam = targetId ? `&target=${encodeURIComponent(targetId)}` : '';
    window.open(`/serve?file=${path}${targetParam}`, '_blank');
  }
}


function initVideoHover() {
  document.querySelectorAll<HTMLVideoElement>('video.thumbnail-video').forEach(video => {
    if (video._hoverInited) return;
    video._hoverInited = true;
    const thumb = video.closest('.thumbnail');
    if (!thumb) return;
    thumb.addEventListener('mouseenter', () => { video.play().catch(() => {}); });
    thumb.addEventListener('mouseleave', () => { video.pause(); video.currentTime = 0; });
  });
}


function closeDropdowns(e: any) {
  const target = e?.target as Element | null;
  if (target?.matches('.dropdown *') || target?.matches('.dropdown-content *')) return;
  document.getElementById('contextmenu')?.dispatchEvent(new Event('Close'));
  const table = document.getElementById('table');
  if (table) table.style.pointerEvents = 'auto';
}


function htmxProcessOOB(data: { htmxResponse: string | null }) {
  if (data.htmxResponse) {
    htmx.swap(document.body, data.htmxResponse, { swapStyle: 'none' });
  }
}


// ---------------------------------------------------------------------------
// TOML editor
// ---------------------------------------------------------------------------

function highlightToml(raw: string): string {
  const esc = (s: string) =>
    s.replace(/&/g, '&amp;').replace(/</g, '&lt;').replace(/>/g, '&gt;');

  const hlValue = (val: string): string => {
    const t = val.trim();
    if (t.startsWith('"') || t.startsWith("'"))
      return `<span class="hl-string">${esc(val)}</span>`;
    if (t === 'true' || t === 'false')
      return `<span class="hl-bool">${esc(val)}</span>`;
    if (/^-?\d/.test(t))
      return `<span class="hl-number">${esc(val)}</span>`;
    return esc(val);
  };

  return raw.split('\n').map(line => {
    if (/^\s*#/.test(line))
      return `<span class="hl-comment">${esc(line)}</span>`;
    if (/^\s*\[/.test(line))
      return `<span class="hl-section">${esc(line)}</span>`;
    const eqIdx = line.indexOf('=');
    if (eqIdx !== -1) {
      const keyPart = line.slice(0, eqIdx);
      const valPart = line.slice(eqIdx + 1);
      return `<span class="hl-key">${esc(keyPart)}</span>=${hlValue(valPart)}`;
    }
    return esc(line);
  }).join('\n') + '\n';
}

function autoResizeTextarea(textarea: HTMLTextAreaElement) {
  textarea.style.height = 'auto';
  textarea.style.height = textarea.scrollHeight + 'px';
}

function initTomlEditor(textarea: HTMLTextAreaElement) {
  if ((textarea as any)._tomlInited) return;
  (textarea as any)._tomlInited = true;
  const pre = textarea.previousElementSibling as HTMLPreElement | null;
  if (!pre?.classList.contains('toml-highlight')) return;
  const update = () => {
    pre.innerHTML = highlightToml(textarea.value);
    autoResizeTextarea(textarea);
  };
  textarea.addEventListener('input', update);
  textarea.addEventListener('keydown', (e: KeyboardEvent) => {
    if (e.key === 's' && (e.ctrlKey || e.metaKey)) {
      e.preventDefault();
      textarea.closest('form')?.requestSubmit();
    }
    if (e.key === 'Tab') {
      e.preventDefault();
      const start = textarea.selectionStart;
      const end = textarea.selectionEnd;
      textarea.value = textarea.value.slice(0, start) + '  ' + textarea.value.slice(end);
      textarea.selectionStart = textarea.selectionEnd = start + 2;
      update();
    }
  });
  update();
}

function initTomlEditors() {
  document.querySelectorAll<HTMLTextAreaElement>('textarea.toml-textarea')
    .forEach(initTomlEditor);
}

type PluginEntryAction = { type: 'url'; value: string } | { type: 'script'; value: string };
declare var filehubPlugins: { name: string; contextMenu: unknown[]; toolbar: { mime: string; label: string; action: PluginEntryAction }[] }[] | undefined;

function executeJsPluginToolbarEntry(entry: JsPluginEntry, filePath: string, fileName: string, fileMime: string, pluginName: string): void {
  if (typeof entry.script === 'function') {
    entry.script({ filePath, fileName, mimeType: fileMime }, createPluginUI(pluginName));
  } else if (typeof entry.script === 'string') {
    runPluginScript(entry.script, filePath, fileName, fileMime, pluginName);
  } else if (entry.url) {
    const url = entry.url
      .replace('{file_path}', encodeURIComponent(filePath))
      .replace('{file_name}', encodeURIComponent(fileName))
      .replace('{mime_type}', encodeURIComponent(fileMime));
    window.open(url, '_blank');
  }
}

function updatePluginToolbarActions() {
  const container = document.getElementById('plugin-toolbar-actions');
  if (!container) return;

  const plugins = (typeof filehubPlugins !== 'undefined' && filehubPlugins) ? filehubPlugins : [];
  const selected = Array.from(document.querySelectorAll<HTMLElement>('#table .table-item.selected'));
  const files = selected.filter(el => el.dataset.ftype !== 'dir');

  container.innerHTML = '';
  if (files.length !== 1) return;

  const file = files[0];
  const filePath = file.dataset.path ?? '';
  const fileName = file.dataset.name ?? '';
  const fileMime = file.dataset.mime ?? '';

  for (const plugin of plugins) {
    for (const entry of plugin.toolbar) {
      if (!fileMime.startsWith(entry.mime)) continue;
      const btn = document.createElement('button');
      btn.className = 'btn btn-control plugin-toolbar-btn';
      btn.textContent = entry.label;
      btn.addEventListener('click', async () => {
        if (entry.action.type === 'script') {
          runPluginScript(entry.action.value, filePath, fileName, fileMime, plugin.name);
          return;
        }
        const urlTemplate = entry.action.value;
        const needsShare = urlTemplate.includes('{share_url}');
        const enc = encodeURIComponent(filePath);
        const targetId = Client.getCurrentTargetId() ?? '';
        const targetParam = targetId ? `&target=${encodeURIComponent(targetId)}` : '';
        const downloadUrl = `${window.location.origin}/download?file=${enc}${targetParam}`;
        if (needsShare) {
          const lookupRes = await Client.filehubFetch(`/share/for-file?file=${enc}`);
          let hash: string;
          if (lookupRes.ok) {
            hash = await lookupRes.text();
          } else {
            if (!confirm(`"${fileName}" is not shared. Create a public share link?`)) return;
            const createRes = await Client.filehubFetch(`/share/auto?file=${enc}`, { method: 'POST' });
            if (!createRes.ok) { alert('Failed to create share link.'); return; }
            hash = await createRes.text();
          }
          const shareUrl = `${window.location.origin}/s/${hash}/file?file=${enc}`;
          const url = urlTemplate
            .replace('{file_path}',    encodeURIComponent(filePath))
            .replace('{file_name}',    encodeURIComponent(fileName))
            .replace('{mime_type}',    encodeURIComponent(fileMime))
            .replace('{download_url}', encodeURIComponent(downloadUrl))
            .replace('{share_url}',    encodeURIComponent(shareUrl));
          window.open(url, '_blank');
        } else {
          const url = urlTemplate
            .replace('{file_path}',    encodeURIComponent(filePath))
            .replace('{file_name}',    encodeURIComponent(fileName))
            .replace('{mime_type}',    encodeURIComponent(fileMime))
            .replace('{download_url}', encodeURIComponent(downloadUrl))
            .replace('{share_url}',    '');
          window.open(url, '_blank');
        }
      });
      container.appendChild(btn);
    }
  }

  const jsPlugins: JsPluginDef[] = window.filehub?._jsPlugins ?? [];
  for (const plugin of jsPlugins) {
    for (const entry of (plugin.toolbar ?? [])) {
      if (!fileMime.startsWith(entry.mime)) continue;
      const btn = document.createElement('button');
      btn.className = 'btn btn-control plugin-toolbar-btn';
      btn.textContent = entry.label ?? plugin.name;
      btn.addEventListener('click', () => {
        executeJsPluginToolbarEntry(entry, filePath, fileName, fileMime, plugin.name);
      });
      container.appendChild(btn);
    }
  }
}

// ---------------------------------------------------------------------------
// Reopening synced windows (see hdesktop/workspace.ts)
// ---------------------------------------------------------------------------

const windowKinds: Workspace.WindowKinds = {
  canReopen: pluginName =>
    pluginName === Doc.VIEWER_PLUGIN || pluginName === Editor.EDITOR_PLUGIN || NodeGraph.getDef(pluginName) !== undefined,
  reopen: win =>
    win.meta.pluginName === Doc.VIEWER_PLUGIN ? reopenViewerWindow(win)
    : win.meta.pluginName === Editor.EDITOR_PLUGIN ? Editor.reopen({ id: win.id, title: win.meta.title, ...win.geometry })
    : reopenNodeWindow(win),
};

/** Run the node plugin again, with its window opened at the saved id and geometry. */
function reopenNodeWindow(win: Live<WindowFields>): void {
  const pluginName = win.meta.pluginName;
  const def = NodeGraph.getDef(pluginName);
  if (!def) return;
  const { inputs, output } = NodeGraph.preparePorts(pluginName, def);
  PluginLog.guard(pluginName, () => def.run(inputs, output, createPluginUI(pluginName, { id: win.id, title: win.meta.title, ...win.geometry })));
}

function reopenViewerWindow(win: Live<WindowFields>): void {
  if (!workspaceStore) return;
  const loc = Doc.getWindowState(workspaceStore.doc(), win.id, Doc.VIEWER_LOCATION_KEY);
  if (!isCompleteLocation(loc)) return;  // saved by an older version without target or type
  const v = new Viewer(loc);
  v.setWinOpts({ id: win.id, ...win.geometry });
  v.show();
}

function isCompleteLocation(loc: unknown): loc is ViewerSaveState {
  const l = loc as ViewerSaveState | null;
  return !!l && typeof l.path === 'string' && typeof l.mime === 'string' && typeof l.targetId === 'string' && !!l.targetId;
}


// Wrap window.filehub.registerPlugin so node defs are picked up automatically
// each time plugins are (re-)registered after an htmx swap. A definition that
// can't work is reported and left out.
const checkedPlugins = new WeakSet<object>();

function acceptPlugin(def: JsPluginDef): boolean {
  if (def && typeof def === 'object') {
    if (checkedPlugins.has(def)) return true;
    checkedPlugins.add(def);
  }
  const problem = PluginLog.checkDef(def);
  if (problem) {
    PluginLog.report({ phase: 'register', plugin: (def as JsPluginDef | null)?.name, file: (def as JsPluginDef | null)?._file, message: problem });
    return false;
  }
  if (def.node) NodeGraph.registerDef(def.name, def.node as any);
  return true;
}

function patchRegisterPlugin(): void {
  const fh = window.filehub;
  if (!fh) return;
  // Already loaded by the page (before this ran): keep the usable ones.
  fh._jsPlugins = fh._jsPlugins.filter(acceptPlugin);
  fh.registerPlugin = (def: JsPluginDef) => { if (acceptPlugin(def)) fh._jsPlugins.push(def); };
}


function runPluginScript(script: string, filePath: string, fileName: string, fileMime: string, pluginName: string): void {
  try {
    const run = new Function(script + '\nreturn run;')();
    if (typeof run !== 'function') {
      console.error('Plugin script must define a function named "run"');
      return;
    }
    run({ filePath, fileName, mimeType: fileMime }, createPluginUI(pluginName));
  } catch (e) {
    console.error('Plugin script error:', e);
  }
}


function initPluginToggles() {
  document.querySelectorAll<HTMLElement>('.plugin-item-header').forEach(header => {
    if ((header as any)._toggleInited) return;
    (header as any)._toggleInited = true;
    header.addEventListener('click', (e: MouseEvent) => {
      if ((e.target as Element).closest('button')) return;
      const item = header.closest('.plugin-item');
      if (!item) return;
      item.classList.toggle('expanded');
      if (item.classList.contains('expanded')) {
        initTomlEditors();
      }
    });
  });
}

// ---------------------------------------------------------------------------

// ---------------------------------------------------------------------------
// Session expiry
// ---------------------------------------------------------------------------

// Fired once (see Client.markSessionExpired) on the first 401. Stop everything
// that talks to the server, freeze workspace sync so nothing stale gets saved
// or pushed, and cover the page with a notice that leads back to /login.
function onSessionExpired(): void {
  stopListenSSE();
  workspaceStore?.suspend();
  showSessionExpiredNotice();
}

function showSessionExpiredNotice(): void {
  if (document.getElementById('session-expired-modal')) return;
  const t = i18n();
  const modal = document.createElement('div');
  modal.id = 'session-expired-modal';
  modal.className = 'modal';
  modal.innerHTML = `
    <div class="modal-content session-expired-content">
      <div class="modal-title-bar"><span></span></div>
      <p class="session-expired-body"></p>
      <div class="session-expired-actions">
        <button type="button" class="btn btn-accent"></button>
      </div>
    </div>`;
  modal.querySelector('.modal-title-bar span')!.textContent = t.session_expired_title;
  modal.querySelector('.session-expired-body')!.textContent  = t.session_expired_body;
  const btn = modal.querySelector<HTMLButtonElement>('button')!;
  btn.textContent = t.session_expired_login;
  btn.addEventListener('click', () => { window.location.href = '/login'; });
  document.body.appendChild(modal);
  btn.focus();
}

// EventSource retries by itself on network errors. It gives up (CLOSED) on a
// non-200 response, and it can't tell us the status. So when it gives up, ask
// /listen once with fetch: a 401 means the session is gone (filehubFetch flags
// it), anything else means try again later.
let _sseReconnectTimer: ReturnType<typeof setTimeout> | null = null;

function scheduleSSEReconnect(delayMs: number): void {
  if (_sseReconnectTimer || Client.isSessionExpired()) return;
  _sseReconnectTimer = setTimeout(async () => {
    _sseReconnectTimer = null;
    const ac = new AbortController();
    try {
      const res = await Client.filehubFetch('/listen', { signal: ac.signal, headers: { Accept: 'text/event-stream' } });
      if (res.ok) startListenSSE();
      else if (res.status !== 401) scheduleSSEReconnect(Math.min(delayMs * 2, 30000));
    } catch {
      scheduleSSEReconnect(Math.min(delayMs * 2, 30000));
    } finally {
      ac.abort();  // we only wanted the status; drop the probe stream
    }
  }, delayMs);
}

function stopListenSSE(): void {
  evtSource?.close();
  evtSource = null;
  if (_sseReconnectTimer) { clearTimeout(_sseReconnectTimer); _sseReconnectTimer = null; }
}

function startListenSSE() {
  if (Client.isSessionExpired()) return;
  if (evtSource && evtSource.readyState !== EventSource.CLOSED) return;

  evtSource = new EventSource('/listen');

  evtSource.onerror = () => {
    if (evtSource?.readyState === EventSource.CLOSED) {
      evtSource = null;
      scheduleSSEReconnect(3000);
    }
  };

  evtSource.onmessage = event => {
    console.log('New update:', JSON.parse(event.data));
  };

  evtSource.addEventListener('Pong', () => console.log('pong'));

  evtSource.addEventListener('TaskCompleted', e => {
    const data = JSON.parse(e.data) as TaskCompleted;
    const label = taskLabels.get(data.taskId) ?? 'Task';
    taskLabels.delete(data.taskId);
    htmxProcessOOB(data);
    Balloon.deleteLongLivedBalloon(data.taskId);
    Balloon.pushBalloon({ kind: 'InfoMsg', msg: `${label} complete`, duration: 3000 });
  });

  evtSource.addEventListener('TaskFailed', e => {
    const data = JSON.parse(e.data) as TaskFailed;
    const label = taskLabels.get(data.taskId) ?? 'Task';
    taskLabels.delete(data.taskId);
    htmxProcessOOB(data);
    Balloon.deleteLongLivedBalloon(data.taskId);
    Balloon.pushBalloon({ kind: 'ErrorMsg', msg: `${label} failed`, duration: 5000 });
  });

  evtSource.addEventListener('DeleteProgressed', e => {
    const data = JSON.parse(e.data) as DeleteProgressed;
    taskLabels.set(data.taskId, 'Delete');
    htmxProcessOOB(data);
    Balloon.pushBalloon({ kind: 'ProgressedMsg', msg: 'Deleting', taskId: data.taskId, progress: data.progress });
  });

  evtSource.addEventListener('PasteProgressed', e => {
    const data = JSON.parse(e.data) as PasteProgressed;
    taskLabels.set(data.taskId, 'Paste');
    htmxProcessOOB(data);
    Balloon.pushBalloon({ kind: 'ProgressedMsg', msg: 'Pasting', taskId: data.taskId, progress: data.progress });
  });

  evtSource.addEventListener('MoveProgressed', e => {
    const data = JSON.parse(e.data) as MoveProgressed;
    taskLabels.set(data.taskId, 'Move');
    htmxProcessOOB(data);
    Balloon.pushBalloon({ kind: 'ProgressedMsg', msg: 'Moving', taskId: data.taskId, progress: data.progress });
  });

  evtSource.addEventListener('UploadProgressed', e => {
    const data = JSON.parse(e.data) as UploadProgressed;
    taskLabels.set(data.taskId, 'Upload');
    htmxProcessOOB(data);
    Balloon.pushBalloon({ kind: 'ProgressedMsg', msg: 'Uploading', taskId: data.taskId, progress: data.progress });
  });

  evtSource.addEventListener('WorkspaceStateChanged', e => {
    const data = JSON.parse(e.data) as { state: unknown };
    workspaceStore?.fromServer(data.state);
  });

  // This user's desktop is now another document (put on a shared desktop, or
  // taken off one): load it.
  evtSource.addEventListener('WorkspaceMoved', () => location.reload());

  // Someone else in the workspace moved (see hdesktop/presence.ts).
  evtSource.addEventListener('PresenceChanged', e => {
    Presence.fromServer((JSON.parse(e.data) as { peers: Presence.Peer[] }).peers);
  });
}


let settingsWindowId: string | null = null;

/**
 * Settings, in a window of its own (local to this tab, like the debug window).
 * Opening it again brings the open one to the front. The panel comes from the
 * server; htmx.ajax swaps it in, so the usual after-swap setup (plugin editors,
 * toggles) runs.
 */
function openSettingsWindow(): void {
  if (settingsWindowId) { Workspace.focusWindow(settingsWindowId); return; }
  const handle = Workspace.openWindow('__settings__', { title: 'Settings', width: 720, height: 640, transient: true });
  handle.body.classList.add('settings-window-body');
  settingsWindowId = handle.id;
  const prevOnClose = handle.onClose;
  handle.onClose = () => { settingsWindowId = null; prevOnClose?.(); };
  handle.show();
  htmx.ajax('GET', '/settings', { target: handle.body, swap: 'innerHTML' }).then(() => PluginList.render());
}


function openDebugWindow(): void {
  const handle = Workspace.openWindow('__debug__', { title: 'Debug', width: 820, height: 560, transient: true });
  handle.body.classList.add('debug-window-body');
  const content = handle.body;

  // ---- tab: state ----
  const stateEl = document.createElement('div');
  stateEl.className = 'debug-tab-panel';

  function stateRow(k: string, v: string): string {
    return `<div class="debug-state-row"><span class="debug-state-key">${esc(k)}</span><span class="debug-state-val">${esc(v)}</span></div>`;
  }
  function stateBlock(label: string, rows: string[]): string {
    const body = rows.length ? rows.join('') : '<div class="debug-state-empty">(empty)</div>';
    return `<div class="debug-state-block"><div class="debug-window-section-label">${label}</div>${body}</div>`;
  }
  function renderStateBlocks(): string {
    const cookieRows = document.cookie.split(';')
      .map(c => c.trim()).filter(Boolean)
      .map(c => { const eq = c.indexOf('='); return stateRow(eq >= 0 ? c.slice(0, eq) : c, eq >= 0 ? c.slice(eq + 1) : ''); });
    const ssRows = Object.entries(sessionStorage)
      .map(([k, v]) => stateRow(k, v.length > 80 ? v.slice(0, 80) + '…' : v));
    const lsRows = Object.keys(localStorage)
      .map(k => { const v = localStorage.getItem(k) ?? ''; return stateRow(k, v.length > 60 ? `${v.length} chars` : v); });
    return stateBlock('cookies', cookieRows)
      + stateBlock('sessionStorage', ssRows)
      + stateBlock('localStorage', lsRows);
  }

  // What's stored first; the buttons that clear it below, in red.
  stateEl.innerHTML = `
    <div id="debug-state-display">${renderStateBlocks()}</div>
    <div class="debug-window-sep"></div>
    <div class="debug-window-section">
      <div class="debug-window-section-label">Clear individual stores</div>
      <div class="debug-window-actions">
        <button class="btn btn-danger debug-btn" id="debug-clear-ls">localStorage</button>
        <button class="btn btn-danger debug-btn" id="debug-clear-ss">sessionStorage</button>
        <button class="btn btn-danger debug-btn" id="debug-clear-cookies">cookies</button>
        <button class="btn btn-danger debug-btn" id="debug-logout">logout</button>
      </div>
    </div>
    <div class="debug-window-sep"></div>
    <div class="debug-window-section">
      <div class="debug-window-section-label">Tabula rasa — clears everything and reloads</div>
      <button class="btn btn-danger debug-btn" id="debug-tabula-rasa">Tabula rasa</button>
    </div>`;

  // ---- tab: workspace sync log ----
  const logEl = document.createElement('div');
  logEl.className = 'debug-tab-panel';

  const logContainer = document.createElement('div');
  logContainer.className = 'debug-sync-log';

  const dirLabel: Record<Debug.SyncDir, string> = { send: '→', recv: '←', event: '⚡' };
  const entries = Debug.getSyncLog();
  if (entries.length === 0) {
    logContainer.innerHTML = '<div class="debug-sync-log-empty">No sync events recorded yet.</div>';
  } else {
    logContainer.innerHTML = entries.map(e => {
      const time = new Date(e.ts).toISOString().slice(11, 23);
      return `<div class="debug-sync-row debug-sync-${e.dir}">` +
        `<span class="debug-sync-time">${esc(time)}</span>` +
        `<span class="debug-sync-dir">${dirLabel[e.dir]}</span>` +
        `<span class="debug-sync-label">${esc(e.label)}</span>` +
        `<span class="debug-sync-detail">${esc(e.detail)}</span>` +
        `</div>`;
    }).join('');
  }
  logEl.appendChild(logContainer);

  // ---- tab: plugins ----
  const pluginsEl = document.createElement('div');
  pluginsEl.className = 'debug-tab-panel';
  const loadedEl = document.createElement('div');
  loadedEl.className = 'debug-window-section debug-plugins-loaded';
  const problemsEl = document.createElement('div');
  problemsEl.className = 'debug-sync-log debug-plugin-problems';
  function renderLoaded(): void {
    const js = window.filehub?._jsPlugins ?? [];
    const rows = js.map(p => {
      const kinds = [p.node && 'node', p.desktop && 'desktop', p.contextMenu?.length && 'menu', p.toolbar?.length && 'toolbar'].filter(Boolean).join(', ');
      return stateRow(p.name, `${p._file ?? ''}${kinds ? ' · ' + kinds : ''}`);
    });
    loadedEl.innerHTML = stateBlock(`loaded JS plugins (${js.length})`, rows);
  }
  function problemRow(p: PluginLog.PluginProblem): HTMLElement {
    const row = document.createElement('details');
    row.className = 'debug-sync-row debug-plugin-problem';
    const who = [p.plugin, p.file].filter(Boolean).join(' · ') || '?';
    row.innerHTML =
      `<summary><span class="debug-sync-time">${esc(new Date(p.at).toISOString().slice(11, 23))}</span>` +
      `<span class="debug-sync-dir">${esc(p.phase)}</span>` +
      `<span class="debug-sync-label">${esc(who)}</span>` +
      `<span class="debug-sync-detail">${esc(p.message)}</span></summary>` +
      (p.stack ? `<pre class="debug-plugin-stack">${esc(p.stack)}</pre>` : '');
    return row;
  }
  function renderProblems(): void {
    const all = PluginLog.getProblems();
    problemsEl.replaceChildren(...(all.length ? all.map(problemRow) : []));
    if (!all.length) problemsEl.innerHTML = '<div class="debug-sync-log-empty">No plugin problems.</div>';
  }
  renderLoaded(); renderProblems();
  const problemsLabel = document.createElement('div');
  problemsLabel.className = 'debug-window-section-label';
  problemsLabel.textContent = 'problems (newest last; click one for the stack)';
  pluginsEl.append(loadedEl, problemsLabel, problemsEl);
  const unsubscribePlugins = PluginLog.onProblem(p => {
    problemsEl.querySelector('.debug-sync-log-empty')?.remove();
    problemsEl.appendChild(problemRow(p));
    renderLoaded();
  });

  const tabs = makeTabs([
    { label: 'State', content: stateEl },
    { label: 'Workspace Sync Log', content: logEl },
    { label: `Plugins${PluginLog.getProblems().length ? ` (${PluginLog.getProblems().length} ⚠)` : ''}`, content: pluginsEl },
  ]);
  content.appendChild(tabs);

  const unsubscribe = Debug.onSyncLog(e => {
    const atBottom = logContainer.scrollHeight - logContainer.scrollTop <= logContainer.clientHeight + 4;
    logContainer.querySelector('.debug-sync-log-empty')?.remove();
    const time = new Date(e.ts).toISOString().slice(11, 23);
    const row = document.createElement('div');
    row.className = `debug-sync-row debug-sync-${e.dir}`;
    row.innerHTML =
      `<span class="debug-sync-time">${esc(time)}</span>` +
      `<span class="debug-sync-dir">${dirLabel[e.dir]}</span>` +
      `<span class="debug-sync-label">${esc(e.label)}</span>` +
      `<span class="debug-sync-detail">${esc(e.detail)}</span>`;
    logContainer.appendChild(row);
    if (atBottom) logContainer.scrollTop = logContainer.scrollHeight;
  });

  handle.show();
  logContainer.scrollTop = logContainer.scrollHeight;

  const prevOnClose = handle.onClose;
  handle.onClose = () => { unsubscribe(); unsubscribePlugins(); prevOnClose?.(); };

  async function serverLogout(): Promise<void> {
    try { await fetch('/logout', { method: 'POST' }); } catch {}
  }
  function refreshStateDisplay(): void {
    stateEl.querySelector('#debug-state-display')!.innerHTML = renderStateBlocks();
  }

  stateEl.querySelector('#debug-clear-ls')!.addEventListener('click', () => {
    localStorage.clear();
    (stateEl.querySelector('#debug-clear-ls') as HTMLButtonElement).textContent = 'cleared ✓';
    refreshStateDisplay();
  });
  stateEl.querySelector('#debug-clear-ss')!.addEventListener('click', () => {
    sessionStorage.clear();
    (stateEl.querySelector('#debug-clear-ss') as HTMLButtonElement).textContent = 'cleared ✓';
    refreshStateDisplay();
  });
  stateEl.querySelector('#debug-clear-cookies')!.addEventListener('click', () => {
    document.cookie.split(';').forEach(c => {
      const name = c.split('=')[0].trim();
      document.cookie = `${name}=;expires=Thu, 01 Jan 1970 00:00:00 GMT;path=/`;
    });
    (stateEl.querySelector('#debug-clear-cookies') as HTMLButtonElement).textContent = 'cleared ✓';
    refreshStateDisplay();
  });
  stateEl.querySelector('#debug-logout')!.addEventListener('click', async () => {
    await serverLogout();
    (stateEl.querySelector('#debug-logout') as HTMLButtonElement).textContent = 'done ✓';
    Client.markSessionExpired();
  });
  stateEl.querySelector('#debug-tabula-rasa')!.addEventListener('click', async () => {
    workspaceStore?.suspend();  // nothing may write the doc back while it's being deleted
    await workspaceStore?.clearStorage();
    localStorage.clear();
    sessionStorage.clear();
    await serverLogout();
    window.location.href = '/';
  });
}
