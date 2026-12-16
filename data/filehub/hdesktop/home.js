/*
 * Home canvas: the home links (file shortcuts) and the desktop tools of the
 * active workspace, each a movable icon whose position is in the workspace doc.
 */
import * as Workspace from './workspace.js';
import { makeMenu, makeClickItem, initMenuFixed } from './contextmenu.js';
import { showShareModal } from '../hshared-modal.js';
import { showFileDetailModal } from './modal.js';
import Viewer from '../viewer.js';
import * as Editor from './editor.js';
import * as Plugins from './pluginLaunch.js';
let canvasEl = null;
// ---------------------------------------------------------------------------
// Public API
// ---------------------------------------------------------------------------
export function isMounted() {
    return canvasEl !== null;
}
export function mount(el) {
    canvasEl = el;
    Workspace.addHomeListener(refresh);
    render();
}
export function unmount() {
    canvasEl = null;
}
export function refresh() {
    if (canvasEl)
        render();
}
/** The Home tab's second row in the sidebar: how many links and tools Home has. */
export function renderSidebarSummary() {
    const label = document.querySelector('.sidebar-home-summary .sidebar-usage-label');
    if (!label)
        return;
    const links = Workspace.getHLinks().length;
    const tools = Plugins.desktopTools().length;
    label.innerHTML = `<i class="bx bx-link"></i> ${links}&emsp;<i class="bx bx-grid-alt"></i> ${tools}`;
}
// ---------------------------------------------------------------------------
// Rendering
// ---------------------------------------------------------------------------
function render() {
    if (!canvasEl)
        return;
    canvasEl.innerHTML = '';
    for (const lnk of Workspace.getHLinks()) {
        canvasEl.appendChild(makeIcon(lnk));
    }
    const placed = Workspace.getToolIconPositions();
    Plugins.desktopTools().forEach((tool, i) => {
        canvasEl.appendChild(makeToolIcon(tool, placed[tool.key] ?? defaultToolPosition(i)));
    });
    renderSidebarSummary();
}
/** Tools nobody has moved yet stand in a column at the right edge. */
function defaultToolPosition(i) {
    const width = canvasEl?.clientWidth || window.innerWidth;
    return { x: Math.max(0, width - 140), y: 64 + i * 120 };
}
function makeToolIcon(tool, pos) {
    const el = document.createElement('div');
    el.className = 'hlink-icon tool-icon';
    el.dataset.tool = tool.key;
    el.style.left = pos.x + 'px';
    el.style.top = pos.y + 'px';
    const art = document.createElement('div');
    art.className = 'hlink-art hlink-app';
    art.innerHTML = `<i class="bx ${tool.icon}"></i>`;
    el.appendChild(art);
    const labelEl = document.createElement('span');
    labelEl.className = 'hlink-label';
    labelEl.textContent = tool.label;
    el.appendChild(labelEl);
    el.addEventListener('contextmenu', e => { e.preventDefault(); e.stopPropagation(); });
    attachDrag(el, pos, (x, y) => Workspace.moveToolIcon(tool.key, x, y), () => Plugins.launchTool(tool));
    return el;
}
function makeIcon(lnk) {
    const el = document.createElement('div');
    el.className = 'hlink-icon';
    el.dataset.hlinkId = lnk.id;
    el.style.left = lnk.x + 'px';
    el.style.top = lnk.y + 'px';
    el.appendChild(makePreview(lnk));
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
// Icon art: a photo tile, an amber folder, or a page with a colored type badge
// ---------------------------------------------------------------------------
function makePreview(lnk) {
    const serveUrl = '/serve?file=' + encodeURIComponent(lnk.clientPath) + '&target=' + encodeURIComponent(lnk.targetId);
    const art = document.createElement('div');
    art.className = 'hlink-art';
    if (lnk.mime.startsWith('image/') || lnk.mime.startsWith('video/')) {
        art.classList.add('hlink-photo');
        const media = document.createElement(lnk.mime.startsWith('image/') ? 'img' : 'video');
        media.draggable = false;
        if (media instanceof HTMLImageElement) {
            media.loading = 'lazy';
        }
        else {
            media.muted = true;
            media.preload = 'metadata';
            media.setAttribute('playsinline', '');
            art.insertAdjacentHTML('beforeend', '<i class="bx bx-play hlink-play"></i>');
        }
        media.src = serveUrl;
        art.prepend(media);
    }
    else if (isFolder(lnk)) {
        art.classList.add('hlink-folder');
        art.innerHTML = '<i class="bx bxs-folder"></i>';
    }
    else {
        const { kind, ext } = fileKind(basename(lnk.path), lnk.mime);
        art.classList.add('hlink-doc');
        art.dataset.kind = kind;
        const badge = document.createElement('span');
        badge.className = 'hlink-ext';
        badge.textContent = ext;
        art.appendChild(badge);
    }
    return art;
}
const KINDS = [
    ['pdf', ['pdf']],
    ['sheet', ['csv', 'tsv', 'xls', 'xlsx', 'ods', 'numbers']],
    ['slides', ['ppt', 'pptx', 'odp', 'key']],
    ['archive', ['zip', 'tar', 'gz', 'tgz', 'bz2', 'xz', '7z', 'rar', 'zst']],
    ['code', ['js', 'ts', 'hs', 'py', 'rs', 'go', 'c', 'h', 'cpp', 'java', 'rb', 'sh', 'json', 'toml', 'yaml', 'yml', 'html', 'css', 'nix', 'sql', 'xml']],
    ['doc', ['txt', 'md', 'rtf', 'doc', 'docx', 'odt', 'tex', 'org', 'log']],
];
/** What color badge a file gets, and the extension to print on it. */
function fileKind(name, mime) {
    const dot = name.lastIndexOf('.');
    const ext = dot > 0 ? name.slice(dot + 1).toLowerCase() : '';
    const kind = KINDS.find(([, exts]) => exts.includes(ext))?.[0]
        ?? (mime.startsWith('audio/') ? 'audio' : mime.startsWith('text/') ? 'doc' : 'file');
    return { kind, ext: ext.slice(0, 4).toUpperCase() || 'FILE' };
}
// ---------------------------------------------------------------------------
// Drag — onClick fires only when pointer didn't move (not a drag)
// ---------------------------------------------------------------------------
function attachDrag(el, pos, onMove, onClick) {
    let active = false;
    let didMove = false;
    let startX = 0, startY = 0, origX = 0, origY = 0;
    el.addEventListener('pointerdown', (e) => {
        if (e.button !== 0)
            return;
        active = true;
        didMove = false;
        startX = e.clientX;
        startY = e.clientY;
        origX = pos.x;
        origY = pos.y;
        el.setPointerCapture(e.pointerId);
        e.preventDefault();
    });
    el.addEventListener('pointermove', (e) => {
        if (!active)
            return;
        const dx = e.clientX - startX;
        const dy = e.clientY - startY;
        if (Math.abs(dx) + Math.abs(dy) > 5) {
            didMove = true;
            el.classList.add('dragging');
        }
        if (didMove) {
            el.style.left = (origX + dx) + 'px';
            el.style.top = (origY + dy) + 'px';
        }
    });
    el.addEventListener('pointerup', (e) => {
        if (!active)
            return;
        active = false;
        el.classList.remove('dragging');
        if (didMove) {
            const dx = e.clientX - startX;
            const dy = e.clientY - startY;
            pos.x = origX + dx;
            pos.y = origY + dy;
            onMove(pos.x, pos.y);
        }
        else {
            onClick();
        }
    });
}
// ---------------------------------------------------------------------------
// Open: behaves like clicking the file in storage
// ---------------------------------------------------------------------------
function openHLink(lnk) {
    const enc = encodeURIComponent(lnk.clientPath);
    const targetEnc = encodeURIComponent(lnk.targetId);
    const serveUrl = `/serve?file=${enc}&target=${targetEnc}`;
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
function goToSource(lnk) {
    const tab = findTargetTab(lnk.targetId);
    if (!tab)
        return;
    const isCurrentTarget = tab.classList.contains('current-target');
    const targetDir = lnk.mime === 'inode/directory' ? lnk.clientPath : dirPath(lnk.clientPath);
    const doCD = () => fireHtmxGet('/cd?dir=' + encodeURIComponent(targetDir));
    if (isCurrentTarget) {
        doCD();
    }
    else {
        document.body.addEventListener('htmx:afterSettle', doCD, { once: true });
        htmx.trigger(tab, 'click');
    }
}
// ---------------------------------------------------------------------------
// Context menu
// ---------------------------------------------------------------------------
function showHLinkMenu(lnk, clientX, clientY) {
    document.getElementById('contextmenu')?.remove();
    const menu = makeMenu();
    const enc = encodeURIComponent(lnk.clientPath);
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
        showFileDetailModal(lnk.label ?? basename(lnk.path), lnk.mtime, lnk.atime, lnk.size, lnk.mime);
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
    initMenuFixed(menu, clientX, clientY);
}
// ---------------------------------------------------------------------------
// Helpers
// ---------------------------------------------------------------------------
function findTargetTab(targetId) {
    for (const tab of document.querySelectorAll('.target-tab')) {
        const hxGet = tab.getAttribute('hx-get') ?? '';
        const tid = new URLSearchParams(hxGet.split('?')[1] ?? '').get('target');
        if (tid === targetId)
            return tab;
    }
    return null;
}
function fireHtmxGet(url) {
    const el = document.createElement('div');
    el.setAttribute('hx-get', url);
    el.setAttribute('hx-swap', 'none');
    document.body.appendChild(el);
    htmx.process(el);
    htmx.trigger(el, 'click');
    requestAnimationFrame(() => el.remove());
}
function dirPath(clientPath) {
    const parts = clientPath.split('/').filter(Boolean);
    parts.pop();
    return '/' + parts.join('/');
}
/** Folders are stored with the folder icon; their mime is a generic one. */
function isFolder(lnk) {
    return lnk.mime === 'inode/directory' || lnk.icon.includes('folder');
}
function basename(path) {
    return path.split('/').filter(Boolean).pop() ?? path;
}
