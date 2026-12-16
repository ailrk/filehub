/*
 * Home canvas: the home links (file shortcuts) and the desktop tools of the
 * active workspace, each a movable icon whose position is in the workspace doc.
 */

import * as Workspace from './workspace.js';
import type { HLink } from './workspace.js';
import { makeMenu, makeClickItem, showMenu } from './contextmenu.js';
import { showShareModal } from '../hshared-modal.js';
import { showFileDetailModal } from './modal.js';
import Viewer from '../viewer.js';
import * as Editor from './editor.js';
import * as Plugins from './pluginLaunch.js';
import * as Thumbnails from './thumbnails.js';
import { fileArt, toolArt } from '../fileArt.js';

declare var htmx: any;

let canvasEl: HTMLElement | null = null;

// ---------------------------------------------------------------------------
// Public API
// ---------------------------------------------------------------------------

export function isMounted(): boolean {
  return canvasEl !== null;
}

let canvasResize: ResizeObserver | null = null;

export function mount(el: HTMLElement): void {
  canvasEl = el;
  Workspace.addHomeListener(refresh);
  // The desktop changes size (sidebar shown or hidden, browser resized): keep icons inside.
  canvasResize?.disconnect();
  canvasResize = new ResizeObserver(placeAll);
  canvasResize.observe(el);
  render();
}

export function unmount(): void {
  canvasResize?.disconnect();
  canvasResize = null;
  canvasEl = null;
}

export function refresh(): void {
  if (canvasEl) render();
}

/** The Home tab's second row in the sidebar: how many links and tools Home has. */
export function renderSidebarSummary(): void {
  const label = document.querySelector('.sidebar-home-summary .sidebar-usage-label');
  if (!label) return;
  const links = Workspace.getHLinks().length;
  const tools = Plugins.desktopTools().length;
  label.innerHTML = `<i class="bx bx-link"></i> ${links}&emsp;<i class="bx bx-grid-alt"></i> ${tools}`;
}

// ---------------------------------------------------------------------------
// Rendering
// ---------------------------------------------------------------------------

function render(): void {
  if (!canvasEl) return;
  canvasEl.innerHTML = '';
  for (const lnk of Workspace.getHLinks()) {
    canvasEl.appendChild(makeIcon(lnk));
  }
  const placed = Workspace.getToolIconPositions();
  Plugins.desktopTools().forEach((tool, i) => {
    canvasEl!.appendChild(makeToolIcon(tool, placed[tool.key] ?? defaultToolPosition(i)));
  });
  placeAll();
  renderSidebarSummary();
  Thumbnails.scan();
}

// ---------------------------------------------------------------------------
// Placement: an icon is shown at its saved place, kept inside the desktop's
// edges. The saved place stays as it was, so an icon pushed in when the
// desktop got narrower goes back once there's room again.
// ---------------------------------------------------------------------------

const savedPlace = new WeakMap<HTMLElement, { x: number; y: number }>();

function place(el: HTMLElement, x: number, y: number): void {
  const maxX = Math.max(0, (canvasEl?.clientWidth  ?? 0) - el.offsetWidth);
  const maxY = Math.max(0, (canvasEl?.clientHeight ?? 0) - el.offsetHeight);
  el.style.left = Math.min(Math.max(0, x), maxX) + 'px';
  el.style.top  = Math.min(Math.max(0, y), maxY) + 'px';
}

function placeAll(): void {
  if (!canvasEl) return;
  for (const el of canvasEl.querySelectorAll<HTMLElement>('.hlink-icon')) {
    const at = savedPlace.get(el);
    if (at) place(el, at.x, at.y);
  }
}

/** Tools nobody has moved yet stand in a column at the right edge. */
function defaultToolPosition(i: number): { x: number; y: number } {
  const width = canvasEl?.clientWidth || window.innerWidth;
  return { x: Math.max(0, width - 140), y: 64 + i * 120 };
}

function makeToolIcon(tool: Plugins.DesktopTool, pos: { x: number; y: number }): HTMLElement {
  const el = document.createElement('div');
  el.className = 'hlink-icon tool-icon';
  el.dataset.tool = tool.key;
  el.title = tool.label;
  savedPlace.set(el, pos);

  el.appendChild(toolArt(tool.icon));

  const labelEl = document.createElement('span');
  labelEl.className = 'hlink-label';
  labelEl.textContent = tool.label;
  el.appendChild(labelEl);

  el.addEventListener('contextmenu', e => { e.preventDefault(); e.stopPropagation(); });
  attachDrag(el, pos, (x, y) => Workspace.moveToolIcon(tool.key, x, y), () => Plugins.launchTool(tool));
  return el;
}

function makeIcon(lnk: HLink): HTMLElement {
  const el = document.createElement('div');
  el.className = 'hlink-icon';
  el.dataset.hlinkId = lnk.id;
  // The full name on hover (the label may be cut short, or renamed).
  el.title = lnk.label && lnk.label !== basename(lnk.path) ? `${lnk.label} (${basename(lnk.path)})` : basename(lnk.path);
  savedPlace.set(el, { x: lnk.x, y: lnk.y });

  el.appendChild(fileArt({
    name: basename(lnk.path), mime: lnk.mime, isDir: isFolder(lnk),
    thumbnail: '/serve?file=' + encodeURIComponent(lnk.clientPath) + '&target=' + encodeURIComponent(lnk.targetId),
  }));

  const labelEl = document.createElement('span');
  labelEl.className = 'hlink-label';
  labelEl.textContent = lnk.label ?? basename(lnk.path);
  el.appendChild(labelEl);

  el.addEventListener('contextmenu', (e) => {
    e.preventDefault();
    e.stopPropagation();
    showHLinkMenu(lnk, e.clientX, e.clientY);
  });

  attachDrag(el, lnk, (x, y) => Workspace.moveHLink(lnk.id, x, y), () => openHLink(lnk));
  return el;
}

// ---------------------------------------------------------------------------
// Drag — onClick fires only when pointer didn't move (not a drag)
// ---------------------------------------------------------------------------

/** Drag an icon (kept inside the desktop); a press without moving is a click. */
function attachDrag(el: HTMLElement, pos: { x: number; y: number }, onMove: (x: number, y: number) => void, onClick: () => void): void {
  let active = false;
  let didMove = false;
  let startX = 0, startY = 0, origX = 0, origY = 0;

  el.addEventListener('pointerdown', (e) => {
    if (e.button !== 0) return;
    active  = true;
    didMove = false;
    startX  = e.clientX; startY = e.clientY;
    origX   = el.offsetLeft; origY = el.offsetTop;   // where it's shown, which may be pushed in
    el.setPointerCapture(e.pointerId);
    e.preventDefault();
  });

  el.addEventListener('pointermove', (e) => {
    if (!active) return;
    const dx = e.clientX - startX;
    const dy = e.clientY - startY;
    if (Math.abs(dx) + Math.abs(dy) > 5) {
      didMove = true;
      el.classList.add('dragging');
    }
    if (didMove) place(el, origX + dx, origY + dy);
  });

  el.addEventListener('pointerup', () => {
    if (!active) return;
    active = false;
    el.classList.remove('dragging');
    if (didMove) {
      // Saved where it was dropped, which is always on screen.
      pos.x = el.offsetLeft;
      pos.y = el.offsetTop;
      savedPlace.set(el, pos);
      onMove(pos.x, pos.y);
    } else {
      onClick();
    }
  });
}

// ---------------------------------------------------------------------------
// Open: behaves like clicking the file in storage
// ---------------------------------------------------------------------------

function openHLink(lnk: HLink): void {
  const enc       = encodeURIComponent(lnk.clientPath);
  const targetEnc = encodeURIComponent(lnk.targetId);
  const serveUrl  = `/serve?file=${enc}&target=${targetEnc}`;

  if (isFolder(lnk)) {
    goToSource(lnk);
    return;
  }

  if (lnk.mime.startsWith('image/') || lnk.mime.startsWith('video/') || lnk.mime.startsWith('audio/')) {
    new Viewer({ path: lnk.clientPath, mime: lnk.mime, targetId: lnk.targetId }).show();
    return;
  }

  if (lnk.mime === 'application/pdf') {
    window.open(serveUrl, '_blank');
    return;
  }

  Editor.open({ targetId: lnk.targetId, path: lnk.clientPath, name: lnk.label ?? basename(lnk.path) });
}

// ---------------------------------------------------------------------------
// Go to source: navigate to the file's storage location (no viewer)
// ---------------------------------------------------------------------------

function goToSource(lnk: HLink): void {
  const tab = findTargetTab(lnk.targetId);
  if (!tab) return;

  const isCurrentTarget = tab.classList.contains('current-target');
  const targetDir = lnk.mime === 'inode/directory' ? lnk.clientPath : dirPath(lnk.clientPath);

  const doCD = () => fireHtmxGet('/cd?dir=' + encodeURIComponent(targetDir));

  if (isCurrentTarget) {
    doCD();
  } else {
    document.body.addEventListener('htmx:afterSettle', doCD, { once: true });
    htmx.trigger(tab, 'click');
  }
}

// ---------------------------------------------------------------------------
// Context menu
// ---------------------------------------------------------------------------

function showHLinkMenu(lnk: HLink, clientX: number, clientY: number): void {
  document.getElementById('contextmenu')?.remove();

  const menu = makeMenu();
  const enc  = encodeURIComponent(lnk.clientPath);

  menu.appendChild(makeClickItem('Go to source', 'bxs-navigation', () => goToSource(lnk)));

  const dl = document.createElement('a');
  dl.className = 'dropdown-item';
  dl.href = '/download?file=' + enc;
  dl.innerHTML = `<i class="bx bx-download"></i><span>Download</span>`;
  menu.appendChild(dl);

  menu.appendChild(makeClickItem('Share', 'bxs-share-alt', () => {
    showShareModal(lnk.clientPath);
  }));

  menu.appendChild(makeClickItem('Details', 'bx-detail', () => {
    showFileDetailModal(
      lnk.label ?? basename(lnk.path),
      lnk.mtime,
      lnk.atime,
      lnk.size,
      lnk.mime,
    );
  }));

  menu.appendChild(document.createElement('hr'));

  menu.appendChild(makeClickItem('Rename label', 'bxs-rename', () => {
    const newLabel = prompt('Label', lnk.label ?? basename(lnk.path));
    if (newLabel !== null) {
      Workspace.relabelHLink(lnk.id, newLabel || null);
      render();
    }
  }));

  menu.appendChild(makeClickItem('Remove from Home', 'bx-trash', () => {
    Workspace.removeHLink(lnk.id);
    render();
  }));

  document.body.appendChild(menu);
  showMenu(menu, clientX, clientY);
}

// ---------------------------------------------------------------------------
// Helpers
// ---------------------------------------------------------------------------

function findTargetTab(targetId: string): HTMLElement | null {
  for (const tab of document.querySelectorAll<HTMLElement>('.target-tab')) {
    const hxGet = tab.getAttribute('hx-get') ?? '';
    const tid   = new URLSearchParams(hxGet.split('?')[1] ?? '').get('target');
    if (tid === targetId) return tab;
  }
  return null;
}

function fireHtmxGet(url: string): void {
  const el = document.createElement('div');
  el.setAttribute('hx-get', url);
  el.setAttribute('hx-swap', 'none');
  document.body.appendChild(el);
  htmx.process(el);
  htmx.trigger(el, 'click');
  requestAnimationFrame(() => el.remove());
}

function dirPath(clientPath: string): string {
  const parts = clientPath.split('/').filter(Boolean);
  parts.pop();
  return '/' + parts.join('/');
}

/** A link's `icon` is the file type it was pinned with ('dir' for a folder; see HLinkFields). */
function isFolder(lnk: HLink): boolean {
  return lnk.icon === 'dir' || lnk.icon.includes('folder') || lnk.mime === 'inode/directory';
}

function basename(path: string): string {
  return path.split('/').filter(Boolean).pop() ?? path;
}
