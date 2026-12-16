import { i18n } from '../i18n.js';
import * as Client from '../client.js';
import { makeModal, appendModal, esc } from '../widget.js';
import { showShareModal, showNewFileModal, showNewFolderModal } from '../hshared-modal.js';
import { showFileDetailModal } from './modal.js';
import * as Home from './home.js';
import * as Workspace from './workspace.js';
import Viewer from '../viewer.js';
import * as Plugins from './pluginLaunch.js';
import * as Editor from './editor.js';
function openViewer(path, mime) {
    const targetId = Client.getCurrentTargetId();
    if (targetId)
        new Viewer({ path, mime, targetId }).show();
}
function getActiveTargetId() {
    const tab = document.querySelector('.target-tab.current-target');
    if (!tab)
        return null;
    const hxGet = tab.getAttribute('hx-get') ?? '';
    return new URLSearchParams(hxGet.split('?')[1] ?? '').get('target');
}
function isHomeTarget() {
    const tab = document.querySelector('.target-tab.current-target');
    return tab?.dataset.targetType === 'home';
}
export function register() {
    document.addEventListener('contextmenu', onContextMenu);
}
function onContextMenu(e) {
    e.preventDefault();
    document.getElementById('contextmenu')?.remove();
    const sidebar = document.getElementById('side-bar');
    if (sidebar?.contains(e.target)) {
        const tab = e.target.closest('.target-tab');
        if (!tab)
            return;
        const menu = buildMenuSidebar(tab);
        document.body.appendChild(menu);
        initMenuFixed(menu, e.clientX, e.clientY);
        return;
    }
    const view = document.getElementById('view');
    const table = document.getElementById('table');
    if (!view?.contains(e.target))
        return;
    // The Home desktop: an empty spot has only the plugins' space entries.
    if (!table) {
        if (!document.getElementById('home-canvas')?.contains(e.target))
            return;
        const menu = buildMenuBackground(false);
        if (!menu)
            return;
        document.body.appendChild(menu);
        initMenuFixed(menu, e.clientX, e.clientY);
        return;
    }
    const item = e.target.closest('.table-item');
    if (!item) {
        const menu = buildMenuBackground(!table.hasAttribute('data-readonly'));
        if (!menu)
            return;
        table.insertAdjacentElement('afterend', menu);
        initMenu(menu, e.pageX, e.pageY);
        table.style.pointerEvents = 'none';
        return;
    }
    const readOnly = table.hasAttribute('data-readonly');
    let menu;
    if (item.classList.contains('selected')) {
        const paths = Array.from(document.querySelectorAll('.table-item.selected'))
            .map(el => el.dataset.path)
            .filter(Boolean);
        menu = buildMenuMany(paths, readOnly);
    }
    else {
        menu = buildMenu1(item, readOnly);
    }
    table.insertAdjacentElement('afterend', menu);
    initMenu(menu, e.pageX, e.pageY);
    table.style.pointerEvents = 'none';
}
function buildMenu1(item, readOnly) {
    const t = i18n();
    const path = item.dataset.path;
    const ftype = item.dataset.ftype;
    const enc = encodeURIComponent(path);
    const menu = makeMenu();
    if (ftype === 'dir') {
        menu.appendChild(makeItem(t.open, 'bxs-folder-open', {
            'hx-get': `/cd?dir=${enc}`, 'hx-swap': 'none',
        }));
    }
    else if (ftype === 'image') {
        menu.appendChild(makeClickItem(t.view, 'bx-show', () => openViewer(path, item.dataset.mime ?? '')));
    }
    else if (ftype === 'video' || ftype === 'audio') {
        menu.appendChild(makeClickItem(t.play, 'bx-play', () => openViewer(path, item.dataset.mime ?? '')));
    }
    else if (ftype === 'pdf') {
        const target = encodeURIComponent(Client.getCurrentTargetId() ?? '');
        menu.appendChild(makeClickItem(t.view, 'bx-show', () => window.open(`/serve?file=${enc}&target=${target}`, '_blank')));
    }
    else {
        const targetId = Client.getCurrentTargetId();
        menu.appendChild(makeClickItem(t.open, 'bx-file', () => {
            if (targetId)
                Editor.open({ targetId, path, name: item.dataset.name ?? decodeURIComponent(path).split('/').pop() });
        }));
    }
    menu.appendChild(makeItem(t.copy, 'bxs-copy-alt', {
        'hx-get': `/files/copy1?file=${enc}`, 'hx-target': '#control-panel', 'hx-swap': 'outerHTML',
    }));
    if (!readOnly) {
        menu.appendChild(makeItem(t.cut, 'bx-cut', {
            'hx-get': `/files/cut1?file=${enc}`, 'hx-target': '#control-panel', 'hx-swap': 'outerHTML',
        }));
    }
    const dl = document.createElement('a');
    dl.className = 'dropdown-item';
    const dlTarget = Client.getCurrentTargetId();
    dl.href = `/download?file=${enc}${dlTarget ? `&target=${encodeURIComponent(dlTarget)}` : ''}`;
    dl.innerHTML = `<i class="bx bx-download"></i><span>${t.download}</span>`;
    menu.appendChild(dl);
    if (!readOnly) {
        const renameEl = makeClickItem(t.rename, 'bxs-rename', () => {
            const filename = decodeURIComponent(path).split('/').pop() ?? path;
            const modal = makeModal('rename-modal');
            const content = modal.querySelector('.modal-content');
            content.innerHTML = `
        <div class="modal-title-bar">
          <span class="bold">${esc(t.modal_confirm)}</span>
          <div class="btn-modal-close" data-close-modal="true"><i class="bx bx-x"></i></div>
        </div>
        <form class="simple-modal-form" hx-post="/files/rename" hx-target="#view" hx-swap="outerHTML"
              hx-on::after-request="this.closest('.modal').dispatchEvent(new Event('Close'))">
          <input type="hidden" name="old" value="${esc(path)}">
          <input class="form-control" type="text" name="new" value="${esc(filename)}">
          <button class="btn btn-accent" type="submit">${esc(t.modal_confirm)}</button>
        </form>`;
            appendModal(modal);
            htmx.process(modal);
            modal.querySelector('input[name="new"]')?.select();
        });
        menu.appendChild(renameEl);
        menu.appendChild(makeItem(t.delete, 'bxs-trash', {
            'hx-delete': `/files/delete?file=${enc}`,
            'hx-swap': 'none', 'hx-confirm': t.confirmDelete1.replace('{}', path),
        }));
    }
    const shareEl = makeClickItem(t.share, 'bxs-share-alt', () => {
        showShareModal(path);
    });
    menu.appendChild(shareEl);
    const detailEl = makeClickItem(t.details, 'bx-detail', () => {
        showFileDetailModal(item.dataset.name ?? '', item.dataset.mtime ?? '', item.dataset.atime ?? '', item.dataset.size ?? '0', item.dataset.mime ?? '');
    });
    menu.appendChild(detailEl);
    if (!isHomeTarget()) {
        const targetId = getActiveTargetId();
        if (targetId) {
            const addToHomeEl = makeClickItem('Add to Home', 'bxs-home', () => {
                Workspace.addHLink(targetId, path, path, item.dataset.mime ?? '', item.dataset.icon ?? 'bx bxs-file-blank', item.dataset.mtime ?? '', item.dataset.atime ?? '', item.dataset.size ?? '0', item.dataset.name ?? null);
                Home.refresh();
            });
            menu.appendChild(document.createElement('hr'));
            menu.appendChild(addToHomeEl);
        }
    }
    const plugins = pluginItems({ filePath: path, fileName: item.dataset.name ?? '', mimeType: item.dataset.mime ?? '' });
    if (plugins.length > 0) {
        menu.appendChild(document.createElement('hr'));
        for (const el of plugins)
            menu.appendChild(el);
    }
    htmx.process(menu);
    return menu;
}
function buildMenuMany(paths, readOnly) {
    const t = i18n();
    const menu = makeMenu();
    const countEl = document.createElement('div');
    countEl.className = 'dropdown-item no-effect';
    countEl.innerHTML = `<i class="bx bx-select-multiple"></i><span>${paths.length} ${t.selected}</span>`;
    menu.appendChild(countEl);
    menu.appendChild(document.createElement('hr'));
    if (!readOnly) {
        const fileParams = paths.map(p => `file=${encodeURIComponent(p)}`).join('&');
        menu.appendChild(makeItem(t.delete, 'bxs-trash', {
            'hx-delete': `/files/delete?${fileParams}`,
            'hx-swap': 'none', 'hx-confirm': t.confirmDeleteLocal.replace('{}', String(paths.length)),
        }));
        menu.appendChild(makeItem(t.copy, 'bxs-copy-alt', {
            'hx-get': `/files/copy?${fileParams}`, 'hx-target': '#control-panel', 'hx-swap': 'outerHTML',
        }));
        menu.appendChild(makeItem(t.cut, 'bx-cut', {
            'hx-get': `/files/cut?${fileParams}`, 'hx-target': '#control-panel', 'hx-swap': 'outerHTML',
        }));
    }
    const fileParams2 = paths.map(p => `file=${encodeURIComponent(p)}`).join('&');
    const dl = document.createElement('a');
    dl.className = 'dropdown-item';
    const dlTarget2 = Client.getCurrentTargetId();
    dl.href = `/download?${fileParams2}${dlTarget2 ? `&target=${encodeURIComponent(dlTarget2)}` : ''}`;
    dl.innerHTML = `<i class="bx bx-download"></i><span>${t.download}</span>`;
    menu.appendChild(dl);
    menu.appendChild(makeItem(t.cancel, 'bx-message-alt-x', {
        'hx-post': '/cancel', 'hx-swap': 'none',
    }));
    htmx.process(menu);
    return menu;
}
/**
 * The menu of an empty spot: file actions when the folder is writable, then
 * the plugins' space entries. Null when it would be empty.
 */
function buildMenuBackground(withFileActions) {
    const menu = makeMenu();
    if (withFileActions)
        appendFileActions(menu);
    const plugins = pluginItems(null);
    if (plugins.length > 0) {
        if (menu.children.length > 0)
            menu.appendChild(document.createElement('hr'));
        for (const el of plugins)
            menu.appendChild(el);
    }
    if (menu.children.length === 0)
        return null;
    htmx.process(menu);
    return menu;
}
function appendFileActions(menu) {
    const t = i18n();
    menu.appendChild(makeClickItem(t.new_folder, 'bxs-folder-plus', () => {
        showNewFolderModal();
    }));
    menu.appendChild(makeClickItem(t.new_file, 'bxs-file-plus', () => {
        showNewFileModal();
    }));
    menu.appendChild(makeClickItem(t.upload, 'bx-upload', () => {
        document.getElementById('file-input')?.click();
    }));
    const hasPaste = !!document.querySelector('#control-panel [hx-post*="paste"]');
    if (hasPaste) {
        menu.appendChild(document.createElement('hr'));
        menu.appendChild(makeItem(t.paste, 'bxs-paste', {
            'hx-post': '/files/paste', 'hx-swap': 'none',
        }));
    }
}
function buildMenuSidebar(tab) {
    const menu = makeMenu();
    const type = tab.dataset.targetType ?? '';
    if (type === 's3') {
        const bucket = tab.dataset.targetName ?? '';
        const copyEl = document.createElement('div');
        copyEl.className = 'dropdown-item';
        copyEl.innerHTML = `<i class="bx bxs-copy"></i><span>Copy bucket name</span>`;
        copyEl.addEventListener('click', () => {
            navigator.clipboard.writeText(bucket).catch(() => { });
            menu.dispatchEvent(new Event('Close'));
        });
        menu.appendChild(copyEl);
    }
    const hxGet = tab.getAttribute('hx-get') ?? '';
    const targetId = new URLSearchParams(hxGet.split('?')[1] ?? '').get('target');
    const url = targetId ? `/?target=${encodeURIComponent(targetId)}` : '/';
    const openEl = document.createElement('div');
    openEl.className = 'dropdown-item';
    openEl.innerHTML = `<i class="bx bx-link-external"></i><span>Open in new tab</span>`;
    openEl.addEventListener('click', () => {
        window.open(url, '_blank');
        menu.dispatchEvent(new Event('Close'));
    });
    menu.appendChild(openEl);
    return menu;
}
/** Menu items for the plugin entries of a file, or of an empty spot (null). */
function pluginItems(file) {
    const items = [];
    let prev = null;
    for (const e of Plugins.menuEntries(file)) {
        if (prev && !prev.isNode && e.isNode)
            items.push(document.createElement('hr'));
        items.push(makeClickItem(e.label, e.icon, e.run));
        prev = e;
    }
    return items;
}
export function makeMenu() {
    const el = document.createElement('div');
    el.className = 'dropdown-content';
    el.id = 'contextmenu';
    return el;
}
export function makeItem(label, icon, attrs) {
    const el = document.createElement('div');
    el.className = 'dropdown-item';
    el.innerHTML = `<i class="bx ${icon}"></i><span>${label}</span>`;
    for (const [k, v] of Object.entries(attrs))
        el.setAttribute(k, v);
    return el;
}
export function makeClickItem(label, icon, onClick) {
    const el = document.createElement('div');
    el.className = 'dropdown-item';
    el.innerHTML = `<i class="bx ${icon}"></i><span>${label}</span>`;
    el.addEventListener('click', () => {
        document.getElementById('contextmenu')?.dispatchEvent(new Event('Close'));
        const table = document.getElementById('table');
        if (table)
            table.style.pointerEvents = 'auto';
        onClick();
    });
    return el;
}
function initMenu(menu, pageX, pageY) {
    menu.style.position = 'absolute';
    menu.style.display = 'block';
    menu.style.left = pageX + 'px';
    menu.style.top = pageY + 'px';
    requestAnimationFrame(() => {
        const rect = menu.getBoundingClientRect();
        if (rect.right > window.innerWidth)
            menu.style.left = (pageX - rect.width) + 'px';
        if (rect.bottom > window.innerHeight)
            menu.style.top = (pageY - rect.height) + 'px';
    });
    menu.addEventListener('Close', () => {
        menu.classList.add('closing');
        menu.addEventListener('animationend', () => menu.remove(), { once: true });
    });
}
export function initMenuFixed(menu, clientX, clientY) {
    menu.style.position = 'fixed';
    menu.style.display = 'block';
    menu.style.left = clientX + 'px';
    menu.style.top = clientY + 'px';
    menu.style.zIndex = '500';
    requestAnimationFrame(() => {
        const rect = menu.getBoundingClientRect();
        if (rect.right > window.innerWidth)
            menu.style.left = (clientX - rect.width) + 'px';
        if (rect.bottom > window.innerHeight)
            menu.style.top = (clientY - rect.height) + 'px';
    });
    menu.addEventListener('Close', () => {
        menu.classList.add('closing');
        menu.addEventListener('animationend', () => menu.remove(), { once: true });
    });
}
