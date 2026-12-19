/*
 * Home canvas: the icons of the active workspace's Home desktop (file links,
 * desktop tools, boxes; see homeItems.ts), each standing where the workspace
 * doc says.
 *
 * Icons are moved by dragging. Several can be selected (drag a rectangle
 * over them, or Ctrl/Shift+click) and then move together. A selection can be
 * put in a box: an icon that holds others, like a folder on a phone's home
 * screen. Dropping icons on a box adds them; opening a box shows what's in
 * it, and dragging something out of there puts it back on the desktop.
 */
import { tr } from '../i18n.js';
import * as Workspace from './workspace.js';
import * as Items from './homeItems.js';
import { makeMenu, makeClickItem, showMenu } from './contextmenu.js';
import { showShareModal } from '../hshared-modal.js';
import { showFileDetailModal } from './modal.js';
import * as Plugins from './pluginLaunch.js';
import * as PluginList from './pluginList.js';
import { createPluginUI } from './pluginUI.js';
import * as Thumbnails from './thumbnails.js';
/** A press that moves less than this is a click, not a drag. */
const DRAG_THRESHOLD = 5;
let canvasEl = null;
let canvasResize = null;
/** The icons on the desktop, by key (Items.keyOf). */
let shown = new Map();
/** Keys of the selected icons. */
const selected = new Set();
/** The box whose contents are shown, if any. */
let openBoxId = null;
// ---------------------------------------------------------------------------
// Public API
// ---------------------------------------------------------------------------
export function isMounted() {
    return canvasEl !== null;
}
export function mount(el) {
    canvasEl = el;
    Workspace.addHomeListener(refresh);
    // The desktop changes size (sidebar shown or hidden, browser resized): keep icons inside.
    canvasResize?.disconnect();
    canvasResize = new ResizeObserver(placeAll);
    canvasResize.observe(el);
    el.addEventListener('pointerdown', startMarquee);
    document.addEventListener('keydown', onKeyDown);
    render();
}
export function unmount() {
    canvasResize?.disconnect();
    canvasResize = null;
    canvasEl?.removeEventListener('pointerdown', startMarquee);
    document.removeEventListener('keydown', onKeyDown);
    canvasEl = null;
    selected.clear();
    openBoxId = null;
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
    canvasEl.replaceChildren();
    shown = new Map();
    for (const item of Items.onDesktop()) {
        const el = Items.icon(item);
        const key = Items.keyOf(item);
        shown.set(key, { el, item });
        savedPlace.set(el, Items.placeOf(item));
        el.addEventListener('contextmenu', e => { e.preventDefault(); e.stopPropagation(); showIconMenu(item, e.clientX, e.clientY); });
        attachDrag(el, item);
        canvasEl.appendChild(el);
    }
    for (const key of selected)
        if (!shown.has(key))
            selected.delete(key);
    showSelection();
    placeAll();
    renderBoxPanel();
    renderSidebarSummary();
    Thumbnails.scan();
}
// ---------------------------------------------------------------------------
// Placement: an icon is shown at its saved place, kept inside the desktop's
// edges. The saved place stays as it was, so an icon pushed in when the
// desktop got narrower goes back once there's room again.
// ---------------------------------------------------------------------------
const savedPlace = new WeakMap();
function place(el, x, y) {
    const maxX = Math.max(0, (canvasEl?.clientWidth ?? 0) - el.offsetWidth);
    const maxY = Math.max(0, (canvasEl?.clientHeight ?? 0) - el.offsetHeight);
    el.style.left = Math.min(Math.max(0, x), maxX) + 'px';
    el.style.top = Math.min(Math.max(0, y), maxY) + 'px';
}
function placeAll() {
    for (const { el } of shown.values()) {
        const at = savedPlace.get(el);
        if (at)
            place(el, at.x, at.y);
    }
}
/** Where an icon is shown now, as a place for the doc. */
const placeNow = (key) => {
    const { el, item } = shown.get(key);
    return { ref: Items.refOf(item), x: el.offsetLeft, y: el.offsetTop };
};
// ---------------------------------------------------------------------------
// Selection
// ---------------------------------------------------------------------------
function showSelection() {
    for (const [key, { el }] of shown)
        el.classList.toggle('selected', selected.has(key));
}
function select(keys) {
    selected.clear();
    for (const key of keys)
        selected.add(key);
    showSelection();
}
/** The selected links and tools: what can go in a box. */
function selectedLeaves() {
    return [...selected].map(key => shown.get(key).item).filter((item) => item.kind !== 'box');
}
/** Press on the empty desktop and drag: a rectangle that selects what it touches. */
function startMarquee(down) {
    const canvas = canvasEl;
    if (!canvas || down.target !== canvas || down.button !== 0)
        return;
    const origin = canvas.getBoundingClientRect();
    const from = { x: down.clientX - origin.left, y: down.clientY - origin.top };
    const marquee = document.createElement('div');
    marquee.className = 'home-marquee';
    let dragged = false;
    canvas.setPointerCapture(down.pointerId);
    const onMove = (e) => {
        const to = { x: e.clientX - origin.left, y: e.clientY - origin.top };
        if (!dragged && Math.abs(to.x - from.x) + Math.abs(to.y - from.y) <= DRAG_THRESHOLD)
            return;
        if (!dragged) {
            dragged = true;
            canvas.appendChild(marquee);
        }
        const left = Math.min(from.x, to.x), top = Math.min(from.y, to.y);
        const right = Math.max(from.x, to.x), bottom = Math.max(from.y, to.y);
        Object.assign(marquee.style, { left: left + 'px', top: top + 'px', width: right - left + 'px', height: bottom - top + 'px' });
        select([...shown].filter(([, { el }]) => el.offsetLeft < right && el.offsetLeft + el.offsetWidth > left &&
            el.offsetTop < bottom && el.offsetTop + el.offsetHeight > top).map(([key]) => key));
    };
    const onUp = () => {
        canvas.removeEventListener('pointermove', onMove);
        canvas.removeEventListener('pointerup', onUp);
        canvas.removeEventListener('pointercancel', onUp);
        marquee.remove();
        if (!dragged)
            select([]); // a click on the empty desktop
    };
    canvas.addEventListener('pointermove', onMove);
    canvas.addEventListener('pointerup', onUp);
    canvas.addEventListener('pointercancel', onUp);
}
function onKeyDown(e) {
    if (e.key !== 'Escape')
        return;
    if (openBoxId)
        closeBox();
    else if (selected.size)
        select([]);
}
// ---------------------------------------------------------------------------
// Dragging icons on the desktop. A press without moving is a click: it opens
// the icon. With Ctrl or Shift it adds the icon to the selection instead.
// ---------------------------------------------------------------------------
function attachDrag(el, item) {
    const key = Items.keyOf(item);
    /** What moves: the selection if this icon is in it, else just this icon. Null: no drag going on. */
    let moving = null;
    let didMove = false;
    let startX = 0, startY = 0;
    let over = null; // the box the pointer is on
    el.addEventListener('pointerdown', e => {
        if (e.button !== 0)
            return;
        e.preventDefault();
        if (e.ctrlKey || e.metaKey || e.shiftKey) {
            select(selected.has(key) ? [...selected].filter(k => k !== key) : [...selected, key]);
            return;
        }
        if (!selected.has(key))
            select([]);
        const keys = selected.has(key) ? [...selected] : [key];
        // From where each is shown, which may be pushed in from its saved place.
        moving = keys.map(k => { const s = shown.get(k).el; return { key: k, el: s, x: s.offsetLeft, y: s.offsetTop }; });
        didMove = false;
        startX = e.clientX;
        startY = e.clientY;
        el.setPointerCapture(e.pointerId);
    });
    el.addEventListener('pointermove', e => {
        if (!moving)
            return;
        const dx = e.clientX - startX, dy = e.clientY - startY;
        if (!didMove && Math.abs(dx) + Math.abs(dy) <= DRAG_THRESHOLD)
            return;
        didMove = true;
        for (const m of moving) {
            m.el.classList.add('dragging');
            place(m.el, m.x + dx, m.y + dy);
        }
        // Something that can go in a box, held over one: show where it would land.
        const carriesLeaf = moving.some(m => shown.get(m.key).item.kind !== 'box');
        over = carriesLeaf ? boxAt(e.clientX, e.clientY, moving.map(m => m.key)) : null;
        for (const [k, s] of shown)
            s.el.classList.toggle('drop-target', k === over);
    });
    const end = (dropped) => {
        if (!moving)
            return;
        const moved = moving;
        moving = null;
        for (const m of moved)
            m.el.classList.remove('dragging');
        if (!dropped) {
            render();
            return;
        }
        if (!didMove) {
            select([]);
            open(item);
            return;
        }
        const boxes = moved.filter(m => shown.get(m.key).item.kind === 'box');
        const leaves = moved.filter(m => shown.get(m.key).item.kind !== 'box');
        if (over) {
            // Into the box. Each keeps the place it had, for when it comes out again.
            const target = over;
            select([]);
            Workspace.placeHomeItems(boxes.map(m => placeNow(m.key)));
            Workspace.boxHomeItems(leaves.map(m => ({ ref: Items.refOf(shown.get(m.key).item), x: m.x, y: m.y })), boxIdOf(target));
        }
        else {
            // Saved where they were dropped, which is always on screen.
            Workspace.placeHomeItems(moved.map(m => placeNow(m.key)));
        }
        render();
    };
    el.addEventListener('pointerup', () => end(true));
    el.addEventListener('pointercancel', () => end(false));
}
/** The box icon under a point, if any (not one of `except`). */
function boxAt(clientX, clientY, except) {
    for (const [key, { el, item }] of shown) {
        if (item.kind !== 'box' || except.includes(key))
            continue;
        const r = el.getBoundingClientRect();
        if (clientX >= r.left && clientX <= r.right && clientY >= r.top && clientY <= r.bottom)
            return key;
    }
    return null;
}
const boxIdOf = (key) => shown.get(key).item.box.id;
function open(item) {
    switch (item.kind) {
        case 'link':
            Items.openLink(item.link);
            break;
        case 'tool':
            Plugins.launchTool(item.tool);
            break;
        case 'box':
            openBoxId = item.box.id;
            renderBoxPanel();
            break;
    }
}
// ---------------------------------------------------------------------------
// A box, open: a panel over the desktop showing what's in it. Click one to
// open it; drag one out of the panel to put it back on the desktop.
// ---------------------------------------------------------------------------
function closeBox() {
    openBoxId = null;
    renderBoxPanel();
}
function renderBoxPanel() {
    const canvas = canvasEl;
    if (!canvas)
        return;
    canvas.querySelector('.home-box-backdrop')?.remove();
    const box = [...shown.values()].map(s => s.item).find((i) => i.kind === 'box' && i.box.id === openBoxId);
    if (!box) {
        openBoxId = null;
        return;
    }
    const backdrop = document.createElement('div');
    backdrop.className = 'home-box-backdrop';
    backdrop.addEventListener('pointerdown', e => { if (e.target === backdrop)
        closeBox(); });
    backdrop.addEventListener('contextmenu', e => { e.preventDefault(); e.stopPropagation(); });
    const panel = document.createElement('div');
    panel.className = 'home-box-panel';
    const name = document.createElement('input');
    name.className = 'home-box-name';
    name.value = box.box.name;
    name.setAttribute('aria-label', tr('Box name'));
    name.addEventListener('change', () => Workspace.renameHomeBox(box.box.id, name.value.trim() || box.box.name));
    name.addEventListener('keydown', e => { if (e.key === 'Enter')
        name.blur(); });
    const grid = document.createElement('div');
    grid.className = 'home-box-grid';
    for (const member of box.members) {
        const el = Items.icon(member);
        el.addEventListener('contextmenu', e => { e.preventDefault(); e.stopPropagation(); showMemberMenu(box, member, e.clientX, e.clientY); });
        attachMemberDrag(el, panel, box, member);
        grid.appendChild(el);
    }
    panel.append(name, grid);
    backdrop.appendChild(panel);
    canvas.appendChild(backdrop);
    Thumbnails.scan();
}
/** In an open box: a click opens the member, dragging it out of the panel takes it out. */
function attachMemberDrag(el, panel, box, member) {
    let active = false;
    let didMove = false;
    let startX = 0, startY = 0;
    el.addEventListener('pointerdown', e => {
        if (e.button !== 0)
            return;
        e.preventDefault();
        active = true;
        didMove = false;
        startX = e.clientX;
        startY = e.clientY;
        el.setPointerCapture(e.pointerId);
    });
    el.addEventListener('pointermove', e => {
        if (!active)
            return;
        const dx = e.clientX - startX, dy = e.clientY - startY;
        if (!didMove && Math.abs(dx) + Math.abs(dy) <= DRAG_THRESHOLD)
            return;
        didMove = true;
        el.classList.add('dragging');
        panel.classList.add('lifting'); // lets the icon be seen outside the panel
        el.style.translate = `${dx}px ${dy}px`;
    });
    const end = (e, dropped) => {
        if (!active)
            return;
        active = false;
        el.classList.remove('dragging');
        panel.classList.remove('lifting');
        el.style.translate = '';
        if (!dropped)
            return;
        if (!didMove) {
            closeBox();
            open(member);
            return;
        }
        const r = panel.getBoundingClientRect();
        const outside = e.clientX < r.left || e.clientX > r.right || e.clientY < r.top || e.clientY > r.bottom;
        if (outside)
            takeOut(box, member, e.clientX, e.clientY);
    };
    el.addEventListener('pointerup', e => end(e, true));
    el.addEventListener('pointercancel', e => end(e, false));
}
/** Out of the box, onto the desktop: where it was dropped, or (no point given) where it stood before. */
function takeOut(box, member, clientX, clientY) {
    const origin = canvasEl.getBoundingClientRect();
    // Dropped: the icon's middle under the pointer (an icon is 108px wide; see .hlink-icon).
    const at = clientX !== undefined && clientY !== undefined
        ? { x: Math.max(0, clientX - origin.left - 54), y: Math.max(0, clientY - origin.top - 40) }
        : Items.placeOf(member);
    Workspace.boxHomeItems([{ ref: Items.refOf(member), ...at }], null);
    // The last one out: an empty box is no box.
    if (box.members.length === 1)
        Workspace.removeHomeBox(box.box.id);
    render();
}
// ---------------------------------------------------------------------------
// Context menus
// ---------------------------------------------------------------------------
function showIconMenu(item, clientX, clientY) {
    document.getElementById('contextmenu')?.remove();
    const menu = makeMenu();
    const key = Items.keyOf(item);
    const leaves = selected.has(key) ? selectedLeaves() : [];
    if (leaves.length > 1) {
        // On a selection: what can be done with all of it.
        menu.appendChild(makeClickItem(tr('Put {n} in a box', { n: leaves.length }), 'bx-box', () => {
            const at = Items.placeOf(item);
            const members = leaves.map(l => ({ ref: Items.refOf(l), ...Items.placeOf(l) }));
            select([]);
            openBoxId = Workspace.addHomeBox(tr('Box'), at, members);
            render();
            canvasEl?.querySelector('.home-box-name')?.select(); // name it right away
        }));
    }
    else if (item.kind === 'link') {
        addLinkItems(menu, item.link);
    }
    else if (item.kind === 'box') {
        menu.appendChild(makeClickItem(tr('Open'), 'bx-folder-open', () => open(item)));
        menu.appendChild(makeClickItem(tr('Take everything out'), 'bx-export', () => {
            Workspace.removeHomeBox(item.box.id);
            render();
        }));
    }
    else {
        addToolItems(menu, item.tool);
    }
    document.body.appendChild(menu);
    showMenu(menu, clientX, clientY);
}
/** What a tool's icon offers: opening it, and what the plugin behind it is. */
function addToolItems(menu, tool) {
    menu.appendChild(makeClickItem(tr('Open'), 'bx-window-open', () => Plugins.launchTool(tool)));
    menu.appendChild(makeClickItem(tr('Details'), 'bx-info-circle', () => PluginList.showDetails(tool.pluginName, title => createPluginUI(tr('Plugin details')).window({ title, width: 420, height: 280 }))));
}
function showMemberMenu(box, member, clientX, clientY) {
    document.getElementById('contextmenu')?.remove();
    const menu = makeMenu();
    menu.appendChild(makeClickItem(tr('Take out of the box'), 'bx-export', () => takeOut(box, member)));
    menu.appendChild(document.createElement('hr'));
    if (member.kind === 'link')
        addLinkItems(menu, member.link);
    else
        addToolItems(menu, member.tool);
    document.body.appendChild(menu);
    showMenu(menu, clientX, clientY);
}
function addLinkItems(menu, lnk) {
    const name = lnk.label ?? Items.basename(lnk.path);
    menu.appendChild(makeClickItem(tr('Go to source'), 'bxs-navigation', () => Items.goToSource(lnk)));
    const dl = document.createElement('a');
    dl.className = 'dropdown-item';
    dl.href = '/download?file=' + encodeURIComponent(lnk.clientPath);
    dl.innerHTML = `<i class="bx bx-download"></i><span>Download</span>`;
    menu.appendChild(dl);
    menu.appendChild(makeClickItem(tr('Share'), 'bxs-share-alt', () => showShareModal(lnk.clientPath)));
    menu.appendChild(makeClickItem(tr('Details'), 'bx-detail', () => showFileDetailModal(name, lnk.mtime, lnk.atime, lnk.size, lnk.mime)));
    menu.appendChild(document.createElement('hr'));
    menu.appendChild(makeClickItem(tr('Rename label'), 'bxs-rename', () => {
        const newLabel = prompt(tr('Label'), name);
        if (newLabel !== null) {
            Workspace.relabelHLink(lnk.id, newLabel || null);
            render();
        }
    }));
    menu.appendChild(makeClickItem(tr('Remove from Home'), 'bx-trash', () => {
        Workspace.removeHLink(lnk.id);
        render();
    }));
}
